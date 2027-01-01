#!/usr/bin/env node
// node outils/jouer.js [--perf] [--captures dossier] [--racine dossier] [--vite]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les recettes aux deux âges, aux 5 tailles d'écran,
// puis les bêtises d'un enfant (erreurs, touches très rapides, doigt qui glisse, retour en pleine recette, rechargement),
// les pannes (mémoire pleine ou interdite, pas de paquet.js, pas de voix) et une sauvegarde d'avant.
// Vérifie : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, aucun débordement.
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
//   --perf      mesure aussi la fluidité, processeur ralenti 4 fois puis 6 fois (images par seconde, longues tâches, délais)
//   --captures  enregistre une image de chaque écran dans le dossier donné
//   --racine    sert un autre dossier que le site (pour comparer avec une ancienne version)
//   --vite      une seule taille d'écran (1180x820) : pour un essai rapide
//   --scene mot seulement les scènes « comme un enfant » dont le nom contient ce mot (sans les parcours)
//   --perf-seule [fichier.json]  rien que les mesures de fluidité
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(option('racine') || path.join(__dirname, '..', '..'));
var SCENE = option('scene');                     // --scene mot : seulement les scènes dont le nom contient ce mot
var CAPTURES = option('captures'), PERF = !!option('perf') || !!option('perf-seule'), VITE = !!option('vite');
var TAILLES = [[1180, 820], [1024, 768], [820, 1180], [390, 844], [844, 390]];
var PARTIE = option('partie');                   // --partie anime4, anime7, 1024x768… ou suites : un seul morceau, pour les lancer côte à côte
var MIN = 44, SEUL = !!option('perf-seule'), SANS12 = !!SCENE;     // --perf-seule : rien que les mesures de fluidité

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function dit(s) { console.log(s); }

var suites = null;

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
// o : { taille, calme, tactile, sansPaquet, init (fonction lancée avant le jeu), memo (sauvegarde à poser), tout }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || TAILLES[0];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: 1, hasTouch: !!o.tactile, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error') erreurs.push('console.error : ' + m.text()); });
  // les polices viennent d'un autre site : on ne dépend pas du réseau pour l'essai
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });
  if (o.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  if (o.init) await page.addInitScript(o.init);
  if (o.memo) await page.addInitScript(function (m) { if (!sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', '1'); localStorage.setItem('patisserie-v1', m); } }, typeof o.memo === 'string' ? o.memo : JSON.stringify(o.memo));
  if (!o.sansAller) {
    await page.goto(base + 'jeu-patisserie/' + (o.tout ? '?tout' : ''));
    await page.waitForFunction(function () { return window.Patisserie && document.body.dataset.ecran === 'accueil'; });
  }
  // sansPaquet : le navigateur signale lui-même la ressource absente, ce n'est pas une erreur du jeu
  return { ctx: ctx, page: page, erreurs: erreurs, tactile: !!o.tactile, calme: !!o.calme,
    erreursJeu: function () { return erreurs.filter(function (e) { return !(o.sansPaquet && /Failed to load resource/.test(e)); }); } };
}
function pause(page, ms) { return page.waitForTimeout(ms); }
async function toucher(j, sel, n) {           // n appuis sur le premier élément qui correspond
  for (var i = 0; i < (n == null ? 1 : n); i++) {
    var l = j.page.locator(sel).first();
    if (j.tactile) await l.tap(); else await l.click();
  }
}
function ecran(page) { return page.evaluate(function () { return document.body.dataset.ecran; }); }

/* ───────── où en est-on ───────── */
// l'étape en cours : celle que le jeu annonce (Patisserie.encours), sinon celle de la recette (anciennes versions)
function etapeEnCours(page, age, i) {
  return page.evaluate(function (a) {
    var P = window.Patisserie, pts = Array.prototype.slice.call(document.querySelectorAll('#ou .pts i'));
    var k = pts.findIndex(function (x) { return x.classList.contains('ici'); });
    var e = P.encours ? P.encours.e : (a.age === 4 ? P.R4 : P.R7)[a.i].etapes[k];
    return { k: k, n: pts.length, e: e, cible: P.cible(e), serie: document.getElementById('atelier').dataset.serie || '' };
  }, { age: age, i: i });
}
function attendreSuite(page, avant) {          // l'étape suivante, ou la fête
  return page.waitForFunction(function (a) {
    if (document.body.dataset.ecran === 'fete') return true;
    var pts = Array.prototype.slice.call(document.querySelectorAll('#ou .pts i'));
    return pts.findIndex(function (x) { return x.classList.contains('ici'); }) !== a.k;
  }, avant, { timeout: 8000 });
}

/* ───────── jouer juste ───────── */
function bonBocal(e) { return (e.a > e.b) === (e.veut === 'plus') ? 'a' : 'b'; }
async function faire(j, x) {                   // les gestes justes de l'étape, sans sonner la cloche
  var e = x.e, page = j.page, i, c;
  switch (e.type) {
    case 'suite':
      for (i = await page.locator('.suite li.ok').count(); i < e.ordre.length; i++) {
        await toucher(j, '.etal .ing[data-geste="' + e.ordre[i] + '"]');
        await page.waitForFunction(function (n) { return document.querySelectorAll('.suite li.ok').length >= n; }, i + 1);
      }
      return false;
    case 'pile': await toucher(j, '.cmd .plus', e.rel === 'egal' ? e.modele : e.rel === 'plus' ? e.modele + 1 : e.modele - 1); return true;
    case 'bocal': await toucher(j, '.bocal[data-geste="' + bonBocal(e) + '"]'); return false;
    case 'partage':
      for (i = 0; i < e.n; i++) await toucher(j, '.ami[data-cible="' + (i % e.amis.length) + '"] .tete');
      return true;
    case 'couper':
      if (e.pourTous) {
        await toucher(j, '.couteau', e.amis.length - 1);
        for (i = 0; i < e.amis.length; i++) await toucher(j, '.ami[data-cible="' + i + '"] .tete');
      } else {
        if (!e.fixe) await toucher(j, '.couteau', e.den - 1);
        await toucher(j, '.ami.moi .tete', (e.fixe || e.den) * e.num / e.den);
      }
      return true;
    case 'verser': await toucher(j, '.verser', x.cible / e.pas); return true;
    case 'peser':
      c = x.cible;
      for (i = 0; i < e.cuilleres.length; i++) { var q = e.cuilleres[i], n = Math.floor(c / q); c -= n * q; if (n) await toucher(j, '.cu .plus[data-q="' + q + '"]', n); }
      return true;
    case 'unites': await toucher(j, '.boite button.un', x.cible); return true;
  }
}
// joue une recette entière ; chaque(x) est appelé à chaque étape, avant de jouer (pour mesurer, photographier)
async function jouerRecette(j, age, i, chaque) {
  var page = j.page;
  await toucher(j, '.case[data-i="' + i + '"]');
  await page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; });
  for (;;) {
    var x = await etapeEnCours(page, age, i);
    if (chaque) await chaque(x, 'avant');
    var cloche = await faire(j, x);
    if (chaque && cloche) await chaque(x, 'fait');
    if (cloche) await toucher(j, '#pret');
    await attendreSuite(page, { k: x.k });
    if (await ecran(page) === 'fete') break;
  }
  await page.waitForFunction(function () { return document.getElementById('fete').classList.contains('sorti'); }, null, { timeout: 8000 });
}

/* ───────── mesurer la mise en page ───────── */
function mesurer(page, min) {
  return page.evaluate(function (MIN) {
    var L = document.documentElement.clientWidth, H = document.documentElement.clientHeight, pb = [];
    function nom(el) {
      var s = el.tagName.toLowerCase() + (el.id ? '#' + el.id : '') + (el.getAttribute('class') ? '.' + String(el.getAttribute('class')).trim().split(/\s+/).join('.') : '');
      return s + (el.dataset && el.dataset.geste ? '[' + el.dataset.geste + ']' : '');
    }
    function visible(el) {
      if (el.closest('[hidden]')) return false;
      var st = getComputedStyle(el); if (st.visibility === 'hidden' || st.display === 'none' || st.pointerEvents === 'none') return false;
      var b = el.getBoundingClientRect(); return b.width > 0 && b.height > 0;
    }
    if (document.documentElement.scrollWidth > L + 1) pb.push('la page déborde en largeur (' + document.documentElement.scrollWidth + ' > ' + L + ')');
    if (document.documentElement.scrollHeight > H + 1) pb.push('la page déborde en hauteur (' + document.documentElement.scrollHeight + ' > ' + H + ')');
    var sec = document.querySelector('main > section:not([hidden])');
    // les cibles : tout ce qu'on peut toucher
    var cibles = Array.prototype.slice.call(document.querySelectorAll('#barre a, #barre button, main button, main a, main [data-geste], main [data-prise], main [data-cible]'))
      .filter(function (el) { return visible(el) && !el.disabled && el.dataset.geste !== 'rien'; });
    cibles.forEach(function (el) {
      var b = el.getBoundingClientRect();
      if (b.width < MIN - 0.5 || b.height < MIN - 0.5) pb.push('cible trop petite : ' + nom(el) + ' ' + Math.round(b.width) + '×' + Math.round(b.height));
      if (b.left < -1 || b.top < -1 || b.right > L + 1 || b.bottom > H + 1) pb.push('hors écran : ' + nom(el) + ' [' + [b.left, b.top, b.right, b.bottom].map(Math.round) + ']');
    });
    // la cloche ne doit rien recouvrir de ce qu'on touche
    var pret = document.getElementById('pret');
    if (pret && visible(pret)) {
      var p = pret.getBoundingClientRect();
      cibles.forEach(function (el) {
        if (el === pret || el.matches('[data-cible], .colonne')) return;
        var b = el.getBoundingClientRect();
        if (Math.min(b.right, p.right) - Math.max(b.left, p.left) > 3 && Math.min(b.bottom, p.bottom) - Math.max(b.top, p.top) > 3) pb.push('la cloche recouvre ' + nom(el));
      });
    }
    // les blocs : tout doit tenir dans l'écran et dans son cadre
    Array.prototype.slice.call((sec || document).querySelectorAll('.enseigne, .portes, .porte, .fronton, #etageres, #fiche, .carton, #atelier, .gloire, .cadeau, .choix, .amis, .ami, .plateau, .coupe, .surplanche, .verre, .balance, .cuilleres, .source, .boite, .saladier, .piles, .cmd, .bocaux, .rangs, .etal, .bolzone, .outils, .picto, .aide, .consigne'))
      .filter(visible).forEach(function (el) {
        var b = el.getBoundingClientRect();
        if (b.left < -1 || b.top < -1 || b.right > L + 1 || b.bottom > H + 1) pb.push('hors écran : ' + nom(el) + ' [' + [b.left, b.top, b.right, b.bottom].map(Math.round) + ']');
      });
    var at = document.getElementById('atelier');
    if (at && visible(at)) {
      var a = at.getBoundingClientRect();
      Array.prototype.slice.call(at.querySelectorAll(':scope > *, .amis, .ami, .plateau, .coupe, .surplanche, .verre, .balance, .cuilleres, .cu, .source, .boite, .saladier, .piles, .cmd, .bocal, .rangs, .etal, .bolzone, .outils, button')).filter(visible).forEach(function (el) {
        var b = el.getBoundingClientRect();
        if (b.left < a.left - 1 || b.top < a.top - 1 || b.right > a.right + 1 || b.bottom > a.bottom + 1) pb.push('sort de l’atelier : ' + nom(el) + ' [' + [b.left - a.left, b.top - a.top, b.right - a.right, b.bottom - a.bottom].map(Math.round) + ']');
      });
    }
    // le texte coupé
    Array.prototype.slice.call(document.querySelectorAll('.consigne, .aide, .porte .quoi, .porte b, .btn, .mots, .nparts, .cadeau p, .gloire h2, h1, .dit, .cu .plus b, .rond.mini, .ligne, .quantite'))
      .filter(visible).forEach(function (el) {
        var marge = parseFloat(getComputedStyle(el).fontSize) * 0.35;   // une interligne serrée n'est pas un texte coupé
        if (el.scrollWidth > el.clientWidth + 1 || el.scrollHeight > el.clientHeight + marge) pb.push('texte coupé : ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' »');
      });
    // la fiche ne doit pas passer sous l'atelier ni sortir de sa colonne
    var carton = document.querySelector('#fiche .carton'), fiche = document.getElementById('fiche');
    if (carton && visible(carton)) {
      var c = carton.getBoundingClientRect(), f = fiche.getBoundingClientRect();
      if (c.bottom > f.bottom + 1 || c.right > f.right + 1) pb.push('le carton dépasse de la fiche [' + Math.round(c.bottom - f.bottom) + ' en bas, ' + Math.round(c.right - f.right) + ' à droite]');
      Array.prototype.slice.call(carton.children).filter(visible).forEach(function (el) {
        var b = el.getBoundingClientRect();
        if (b.bottom > c.bottom + 1 || b.right > c.right + 1 || b.left < c.left - 1) pb.push('dépasse du carton : ' + nom(el));
      });
    }
    return pb;
  }, min || MIN);
}
var nCapture = 0;
async function photo(page, nom) {
  if (!CAPTURES) return;
  fs.mkdirSync(CAPTURES, { recursive: true });
  await page.screenshot({ path: path.join(CAPTURES, nom + '.png') });
  nCapture++;
}
async function controler(j, ou) {
  var pb = await mesurer(j.page);
  ok(!pb.length, ou + ' : ' + pb.join(' ; '));
  await photo(j.page, ou.replace(/[^\w.-]+/g, '_'));
}

/* ───────── 1. toutes les recettes, aux deux âges, à chaque taille ───────── */
async function parcours(nav, base, taille, o) {
  var nomT = taille[0] + 'x' + taille[1], j = await ouvrir(nav, base, { taille: taille, calme: o.calme, tactile: o.tactile });
  var page = j.page, vus = {};
  if (o.mesure) await controler(j, nomT + ' accueil');
  for (var a = 0; a < 2; a++) {
    var age = a ? 7 : 4;
    if (o.age && o.age !== age) continue;
    await toucher(j, '#age' + age);
    if (o.mesure) await controler(j, nomT + ' ' + age + 'ans vitrine vide');
    for (var i = 0; i < 10; i++) {
      await jouerRecette(j, age, i, async function (x, quand) {
        if (o.mesure) await controler(j, nomT + ' ' + age + 'ans r' + (i + 1) + ' e' + (x.k + 1) + ' ' + x.e.type + (x.e.base != null ? '-calcul' : x.e.pourTous ? '-tous' : x.e.fixe ? '-fixe' : '') + (quand === 'fait' ? ' fait' : ''));
        if (quand === 'fait') return;
        // une erreur exprès, une fois par type d'étape : l'aide doit tenir à l'écran elle aussi
        var cle = age + x.e.type + (x.e.base != null ? 'c' : x.e.pourTous ? 't' : x.e.fixe ? 'f' : '');
        if (o.mesure && !vus[cle] && x.e.type !== 'suite' && x.e.type !== 'bocal') {
          vus[cle] = 1;
          await toucher(j, '#pret'); await pause(page, 750); await toucher(j, '#pret');      // après une erreur, la cloche est sourde un instant
          await pause(page, 150);
          await controler(j, nomT + ' ' + age + 'ans r' + (i + 1) + ' e' + (x.k + 1) + ' ' + x.e.type + ' aide');
          await pause(page, 750);
        }
      });
      if (o.mesure) await controler(j, nomT + ' ' + age + 'ans r' + (i + 1) + ' fete');
      if (i < 9) { await toucher(j, '#suivante'); await toucher(j, '#maison'); } else await toucher(j, '#versvitrine');
      await page.waitForFunction(function () { return document.body.dataset.ecran === 'vitrine'; });
    }
    var m = await page.evaluate(function () { return JSON.parse(localStorage.getItem('patisserie-v1')); });
    ok(m.fait[age].length === 10, nomT + ' ' + age + ' ans : 10 recettes notées (' + m.fait[age].length + ')');
    ok(m.paquets['patisserie-' + age + '-etagere-1'] === 1 && m.paquets['patisserie-' + age + '-etagere-2'] === 1, nomT + ' ' + age + ' ans : deux paquets notés');
    var alb = await page.evaluate(function (a) { return JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}'); }, age);
    ok(alb.paquets === 2 && alb.recus && alb.recus['patisserie-' + age + '-etagere-1'] && alb.recus['patisserie-' + age + '-etagere-2'], nomT + ' ' + age + ' ans : deux paquets posés dans l’album (Paquet.donner)');
    if (o.mesure) await controler(j, nomT + ' ' + age + 'ans vitrine pleine');
    await toucher(j, '#maison');
  }
  if (!o.age) ok(await page.locator('#age4 .ou').textContent() === '10 / 10' && await page.locator('#age7 .ou').textContent() === '10 / 10', nomT + ' : l’accueil affiche 10 / 10 aux deux âges');
  ok(!j.erreursJeu().length, nomT + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
}


/* ───────── la fluidité (--perf) ───────── */
// Dans la page : compteur d'images (requestAnimationFrame), longues tâches, délai entre le toucher et l'image suivante.
function sondes() {
  var S = window.__sondes = { images: [], longues: [], touchers: [], pret: 0, compte: 0 };
  S.lancer = function () {          // le compteur d'images ne tourne que pendant une mesure : compter réveille le fil principal
    var moi = S.compte = (S.compte || 0) + 1;
    requestAnimationFrame(function tour(t) { if (S.compte !== moi) return; S.images.push(t); requestAnimationFrame(tour); });
  };
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { S.longues.push(Math.round(e.duration)); }); }).observe({ type: 'longtask', buffered: true }); } catch (e) { /* pas de mesure */ }
  window.addEventListener('pointerdown', function (ev) {
    var t0 = ev.timeStamp;
    requestAnimationFrame(function () { setTimeout(function () { S.touchers.push(Math.round(performance.now() - t0)); }, 0); });
  }, true);
  (function attend() {      // le premier écran jouable : les deux portes sont dessinées
    var d = document.querySelector('#age7 .dessin svg');
    if (d && document.body.dataset.ecran === 'accueil') requestAnimationFrame(function () { setTimeout(function () { S.pret = Math.round(performance.now()); }, 0); }); else setTimeout(attend, 5);
  })();
}
function debutMesure(page) { return page.evaluate(function () { var S = window.__sondes; S.images = []; S.longues = []; S.lancer(); }); }
function finMesure(page) {
  return page.evaluate(function () {
    var S = window.__sondes, t = S.images, d = [], i; S.compte += 1;
    for (i = 1; i < t.length; i++) d.push(t[i] - t[i - 1]);
    var duree = t.length > 1 ? t[t.length - 1] - t[0] : 0;
    return { ips: duree ? Math.round(d.length / duree * 10000) / 10 : 0, pire: d.length ? Math.round(Math.max.apply(null, d)) : 0,
      lentes: d.filter(function (x) { return x > 34; }).length, n: d.length, longues: S.longues.length, longueMax: S.longues.length ? Math.max.apply(null, S.longues) : 0, longueSomme: S.longues.reduce(function (a, b) { return a + b; }, 0) };
  });
}
async function fluidite(nav, base, taux, auRepos) {      // auRepos : on ne compte pas les images, on regarde ce qui travaille quand personne ne touche à rien
  var neuf = ['sables', 'crepes', 'yaourt', 'muffins', 'tartefraise', 'chocolat', 'madeleines', 'tartecitron', 'cupcakes'];
  var j = await ouvrir(nav, 'about:blank#', { tactile: true, memo: { fait: { 4: neuf, 7: [] }, paquets: { 'patisserie-4-etagere-1': 1 }, muet: false }, init: sondes, sansAller: true });
  var page = j.page, cdp = await j.ctx.newCDPSession(page), r = { taux: taux };
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: taux });
  await page.goto(base + 'jeu-patisserie/');
  await page.waitForFunction(function () { return window.__sondes && window.__sondes.pret; });
  r.pret = await page.evaluate(function () { return window.__sondes.pret; });
  r.chargement = await page.evaluate(function () { return window.__sondes.longues.reduce(function (a, b) { return a + b; }, 0); });
  await cdp.send('Performance.enable');
  async function compteurs() { var m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(function (x) { m[x.name] = x.value; }); m.t = Date.now(); return m; }
  var c0 = null;
  async function debut() { if (auRepos) return; await debutMesure(page); c0 = await compteurs(); }
  async function fin(nom) {       // en plus des images : la part du temps où le fil principal travaille, et ce qu'il recalcule
    if (auRepos) return;
    var c1 = await compteurs(), m = await finMesure(page), s = (c1.t - c0.t) / 1000;
    m.occupe = Math.round((c1.TaskDuration - c0.TaskDuration) / s * 100); m.style = Math.round((c1.RecalcStyleDuration - c0.RecalcStyleDuration) / s * 1000);
    m.miseEnPage = Math.round((c1.LayoutDuration - c0.LayoutDuration) / s * 1000); m.script = Math.round((c1.ScriptDuration - c0.ScriptDuration) / s * 1000);
    r[nom] = m;
  }
  async function phase(nom, ms) { if (auRepos) return; await debut(); await pause(page, ms); await fin(nom); }
  // au repos : personne ne touche à rien, on ne compte pas les images (compter réveille le fil principal) ; ce qui travaille encore, ce sont les animations
  r.repos = {};
  async function repos(nom, ms) {
    if (!auRepos) return;
    await pause(page, 400);
    var a = await compteurs(); await pause(page, ms); var b = await compteurs(), s = (b.t - a.t) / 1000;
    r.repos[nom] = { occupe: Math.round((b.TaskDuration - a.TaskDuration) / s * 100), recalculs: Math.round((b.RecalcStyleCount - a.RecalcStyleCount) / s), misesEnPage: Math.round((b.LayoutCount - a.LayoutCount) / s) };
  }
  await pause(page, 1200); await repos('accueil', 2000);
  await phase('accueil', 2500);
  await toucher(j, '#age4'); await pause(page, 1200); await repos('vitrine', 2000);
  await phase('vitrine', 3000);
  await page.evaluate(function () { window.__sondes.touchers = []; });
  await debut();
  await toucher(j, '.case[data-i="9"]');
  await page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; });
  for (;;) {                    // la dernière recette des 4 ans : suite de 7, bocal, couper pour 4, partage de 8
    var x = await etapeEnCours(page, 4, 9);
    await pause(page, 600); await repos('étape ' + x.e.type, 1500);
    if (await faire(j, x)) { await pause(page, 600); await toucher(j, '#pret'); }
    if (x.k === x.n - 1) break;
    await attendreSuite(page, { k: x.k });
  }
  await fin('recette');
  r.touchers = await page.evaluate(function () { return window.__sondes.touchers.slice(); });
  await phase('fete', 7000);
  if (auRepos) { await pause(page, 9000); await repos('fête', 2000); }      // four éteint, confettis tombés : il reste les rayons, la vapeur, les bougies
  ok(!j.erreursJeu().length, 'fluidité ×' + taux + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
  return r;
}
function mediane(t) { var u = t.slice().sort(function (a, b) { return a - b; }); return u.length ? u[Math.floor(u.length / 2)] : 0; }
async function mesuresPerf(nav, base) {
  dit('\nFluidité, processeur ralenti (1180x820, au doigt, 4 ans : accueil, vitrine, dernière recette, fête)');
  var tout = [];
  for (var t of [4, 6]) {
    var r = await fluidite(nav, base, t); tout.push(r);
    r.repos = (await fluidite(nav, base, t, true)).repos;
    dit('  ralenti ×' + t + ' : premier écran jouable ' + r.pret + ' ms (longues tâches au chargement : ' + r.chargement + ' ms)');
    ['accueil', 'vitrine', 'recette', 'fete'].forEach(function (n) {
      var p = r[n];
      dit('    ' + (n + '      ').slice(0, 8) + ' ' + String(p.ips).padStart(5) + ' images/s   pire image ' + String(p.pire).padStart(4) + ' ms   images > 34 ms : ' + String(p.lentes).padStart(3) + ' / ' + p.n +
        '   longues tâches : ' + p.longues + ' (max ' + p.longueMax + ' ms)   fil principal occupé ' + String(p.occupe).padStart(3) + ' % (par seconde : script ' + p.script + ' ms, styles ' + p.style + ' ms, mise en page ' + p.miseEnPage + ' ms)');
    });
    dit('    au repos (fil principal occupé, recalculs de style et mises en page par seconde) : ' + Object.keys(r.repos).map(function (n) { var p = r.repos[n]; return n + ' ' + p.occupe + ' % ' + p.recalculs + '/' + p.misesEnPage; }).join(' · '));
    var tt = r.touchers;
    dit('    toucher → image suivante : médiane ' + mediane(tt) + ' ms, pire ' + (tt.length ? Math.max.apply(null, tt) : 0) + ' ms (' + tt.length + ' touchers)');
    // garde-fous larges : la machine d'essai n'est pas une tablette, on ne refuse que l'effondrement
    ok(r.recette.ips >= 20, 'fluidité ×' + t + ' : moins de 20 images/s pendant la recette (' + r.recette.ips + ')');
    ok(mediane(tt) <= 250, 'fluidité ×' + t + ' : plus de 250 ms entre le toucher et l’image (' + mediane(tt) + ')');
  }
  var sortie = [option('perf'), option('perf-seule')].filter(function (x) { return typeof x === 'string'; })[0];
  if (sortie) fs.writeFileSync(sortie, JSON.stringify(tout, null, 1));
}

/* ───────── 3. comme un enfant : erreurs, doigts pressés, pannes ───────── */
function lire(page) {           // ce que le jeu sait : l'étape posée, son état, l'écran, la mémoire
  return page.evaluate(function () {
    var P = window.Patisserie, m = null; try { m = JSON.parse(localStorage.getItem('patisserie-v1')); } catch (e) { m = 'interdit'; }
    var pts = Array.prototype.slice.call(document.querySelectorAll('#ou .pts i')), a = document.querySelector('#fiche .aide');
    return { e: P.encours && P.encours.e, s: P.encours && P.encours.s, ecran: document.body.dataset.ecran, memo: m, serie: document.getElementById('atelier').dataset.serie,
      k: pts.findIndex(function (x) { return x.classList.contains('ici'); }), aide: a && !a.hidden ? a.textContent : '' };
  });
}
async function entrer(j, age, i) {
  if (await ecran(j.page) === 'accueil') await toucher(j, '#age' + age);
  await toucher(j, '.case[data-i="' + i + '"]');
  await j.page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; });
}
async function avancer(j, age, i, jusqua) {       // joue juste jusqu'à l'étape de rang « jusqua » (comptée à partir de 0)
  for (;;) {
    var x = await etapeEnCours(j.page, age, i);
    if (x.k >= jusqua) return x;
    if (await faire(j, x)) await toucher(j, '#pret');
    await attendreSuite(j.page, { k: x.k });
  }
}
async function finir(j, age, i) {                 // termine la recette en cours et attend la fête
  for (;;) {
    var x = await etapeEnCours(j.page, age, i);
    if (await faire(j, x)) await toucher(j, '#pret');
    await attendreSuite(j.page, { k: x.k });
    if (await ecran(j.page) === 'fete') break;
  }
  await j.page.waitForFunction(function () { return document.getElementById('fete').classList.contains('sorti'); }, null, { timeout: 8000 });
}
async function milieu(page, sel) { var b = await page.locator(sel).first().boundingBox(); return { x: b.x + b.width / 2, y: b.y + b.height / 2 }; }
// un doigt qui glisse : de vrais événements tactiles (touchstart, touchmove, touchend → pointer events du navigateur)
async function glisserDoigt(j, de, vers, o) {
  var cdp = j.cdp || (j.cdp = await j.ctx.newCDPSession(j.page)), n = 8;
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: de.x, y: de.y }] });
  for (var i = 1; i <= n; i++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: de.x + (vers.x - de.x) * i / n, y: de.y + (vers.y - de.y) * i / n }] }); await pause(j.page, 16); }
  await cdp.send('Input.dispatchTouchEvent', { type: o && o.annule ? 'touchCancel' : 'touchEnd', touchPoints: [] });
  await pause(j.page, 60);
}
async function sonner(j) { await pause(j.page, 720); await toucher(j, '#pret'); }      // la cloche, hors de son instant de surdité
async function mesurerPose(page) { await pause(page, 600); return mesurer(page); }      // le temps que les petits sursauts d'animation retombent
function sansErreur(j, quoi) { ok(!j.erreursJeu().length, quoi + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | ')); }

var SCENES = {
  'erreurs et aides, 4 ans (suite, pile, partage au doigt)': async function (nav, base) {
    var j = await ouvrir(nav, base, { tactile: true }), page = j.page, t, x, m, a, b;
    await entrer(j, 4, 0);
    // la suite : un mauvais ingrédient → une aide, et une courte pause pendant laquelle taper partout ne sert à rien
    t = await lire(page);
    var faux = t.e.etal.filter(function (g) { return g !== t.e.ordre[0]; })[0];
    await toucher(j, '.ing[data-geste="' + faux + '"]');
    ok(/image qui brille/.test((await lire(page)).aide), 'suite : une erreur affiche l’aide');
    await toucher(j, '.ing[data-geste="' + t.e.ordre[0] + '"]');
    ok((await lire(page)).s.fait === 0, 'suite : juste après une erreur, les touches sont ignorées un instant (pas de réussite en tapant partout)');
    await pause(page, 800);
    for (var n = 0; n < 6; n++) await toucher(j, '.ing[data-geste="' + faux + '"]');       // six erreurs à la file
    await pause(page, 800);
    ok(await page.locator('.ing.indice').count() === 1 && await page.locator('.ing.indice').getAttribute('data-geste') === t.e.ordre[0], 'suite : après deux erreurs, le bon ingrédient est montré');
    a = await milieu(page, '.ing.indice'); await page.touchscreen.tap(a.x, a.y);            // il sautille : on vise son milieu
    await page.waitForFunction(function () { return document.querySelectorAll('.suite li.ok').length === 1; });
    x = await avancer(j, 4, 0, 1);
    // la pile : la cloche sans rien faire, puis trop haut, puis dix appuis très rapides
    await sonner(j); t = await lire(page);
    ok(/plus petite que la mienne/.test(t.aide) && t.k === 1, 'pile : sonner trop tôt donne une aide et ne fait pas avancer');
    await page.evaluate(function () { for (var i = 0; i < 14; i++) document.querySelector('.cmd .plus').click(); });
    t = await lire(page);
    ok(t.s.v === t.e.max, 'pile : quatorze appuis d’un coup ne dépassent pas le maximum (' + t.s.v + ' / ' + t.e.max + ')');
    await sonner(j); ok(/dépasse la mienne/.test((await lire(page)).aide), 'pile : trop haute, l’aide le dit');
    await page.evaluate(function () { for (var i = 0; i < 14; i++) document.querySelector('.cmd .moins').click(); });
    ok((await lire(page)).s.v === 0, 'pile : on ne descend pas sous zéro');
    await pause(page, 750);
    x = await avancer(j, 4, 0, 2);
    // le partage : au doigt qui glisse
    a = await milieu(page, '.plateau .piece'); b = await milieu(page, '.ami[data-cible="1"] .assiette');
    await glisserDoigt(j, a, b); t = await lire(page);
    ok(t.s.a[1] === 1 && t.s.reste === t.e.n - 1, 'partage : glisser une pièce du plateau à une assiette');
    await glisserDoigt(j, a, { x: 30, y: 300 }); t = await lire(page);
    ok(t.s.reste === t.e.n - 1, 'partage : lâcher à côté ne perd rien');
    await glisserDoigt(j, a, b, { annule: true }); t = await lire(page);
    ok(t.s.reste === t.e.n - 1 && await page.locator('.fantome').count() === 0, 'partage : un geste interrompu (pointercancel) ne laisse rien traîner');
    await sonner(j); ok(/Il en reste/.test((await lire(page)).aide), 'partage : sonner avant d’avoir tout donné → « il en reste »');
    for (n = 0; n < t.e.n - 1; n++) await toucher(j, '.ami[data-cible="1"] .tete');
    await toucher(j, '.ami[data-cible="1"] .tete');       // plus rien sur le plateau : sans effet
    await sonner(j); t = await lire(page);
    ok(/Comptons ensemble/.test(t.aide) && await page.locator('.ami.trop .nb').isVisible(), 'partage : inégal → on compte ensemble, les nombres s’affichent, celui qui en a trop est entouré');
    m = await mesurerPose(page); ok(!m.length, 'partage inégal, pièces empilées dans une assiette : ' + m.join(' ; '));
    a = await milieu(page, '.ami[data-cible="1"] .piece'); b = await milieu(page, '.ami[data-cible="0"] .assiette');
    for (n = 0; n < t.e.n / 2; n++) await glisserDoigt(j, a, b);
    t = await lire(page); ok(t.s.a[0] === t.s.a[1], 'partage : glisser d’une assiette à l’autre');
    await sonner(j); await attendreSuite(page, { k: 2 });
    ok(await ecran(page) === 'fete', 'partage réparé → la recette est finie');
    sansErreur(j, 'erreurs 4 ans'); await j.ctx.close();
  },
  'les bocaux : pas de réussite au hasard': async function (nav, base) {
    var j = await ouvrir(nav, base, {}), page = j.page, t, u;
    await toucher(j, '#age4'); await page.evaluate(function () { location.search = '?tout'; });
    await page.waitForFunction(function () { return window.Patisserie && document.body.dataset.ecran === 'accueil'; });
    await entrer(j, 4, 1); await avancer(j, 4, 1, 2);
    t = await lire(page);
    var bon = bonBocal(t.e), mauvais = bon === 'a' ? 'b' : 'a';
    await toucher(j, '.bocal[data-geste="' + mauvais + '"]');
    ok(await page.locator('.rangs').isVisible() && /deux par deux/.test((await lire(page)).aide), 'bocal : une erreur met les deux bocaux en rang, deux par deux');
    await toucher(j, '.bocal[data-geste="' + bon + '"]');
    await pause(page, 900);
    await toucher(j, '.bocal[data-geste="' + bon + '"]');
    await page.waitForFunction(function (s) { return document.getElementById('atelier').dataset.serie !== s; }, t.serie, { timeout: 6000 });
    u = await lire(page);
    ok(u.k === 2 && u.ecran === 'jeu' && (u.e.a !== t.e.a || u.e.b !== t.e.b), 'bocal : trouvé après une erreur → une seconde question, avec d’autres bocaux (' + t.e.a + '/' + t.e.b + ' puis ' + u.e.a + '/' + u.e.b + ')');
    ok(!(await page.locator('.rangs').isVisible()), 'bocal : la seconde question est sans aide');
    await toucher(j, '.bocal[data-geste="' + bonBocal(u.e) + '"]');
    await attendreSuite(page, { k: 2 });
    ok(await ecran(page) === 'fete', 'bocal : la seconde réponse juste termine l’étape');
    sansErreur(j, 'bocaux'); await j.ctx.close();
  },
  'erreurs et aides, 7 ans (verser, peser, compter, fractions)': async function (nav, base) {
    var j = await ouvrir(nav, base, { tout: true }), page = j.page, t, m, n, b;
    await entrer(j, 7, 0);
    // verser : garder le doigt appuyé répète le geste ; le doigt qui sort du bouton l'arrête
    b = await milieu(page, '.verser');
    await page.mouse.move(b.x, b.y); await page.mouse.down(); await pause(page, 1000); await page.mouse.up();
    t = await lire(page); ok(t.s.v >= 3 * t.e.pas && t.s.v <= 5 * t.e.pas, 'verser : une seconde d’appui verse 3 à 5 fois (' + t.s.v + ' mL)');
    await page.mouse.down(); await pause(page, 100); await page.mouse.move(b.x - 300, b.y + 200, { steps: 3 }); n = (await lire(page)).s.v; await pause(page, 900);
    ok((await lire(page)).s.v === n, 'verser : le doigt glisse hors du bouton → ça s’arrête'); await page.mouse.up();
    await page.evaluate(function () { var b = document.querySelector('.verser'); for (var i = 0; i < 30; i++) b.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, pointerType: 'touch' })), b.dispatchEvent(new PointerEvent('pointerup', { bubbles: true })); });
    t = await lire(page); ok(t.s.v === t.e.max, 'verser : trente appuis d’un coup ne débordent pas (' + t.s.v + ' / ' + t.e.max + ')');
    await sonner(j); ok(/un peu trop/.test((await lire(page)).aide), 'verser : trop → aide');
    await sonner(j); ok(await page.locator('.verre .repere').isVisible() && /repère rose/.test((await lire(page)).aide), 'verser : deuxième erreur → le repère rose apparaît');
    m = await mesurerPose(page); ok(!m.length, 'verser avec aide : ' + m.join(' ; '));
    await toucher(j, '.retirer', (t.e.max - t.e.cible) / t.e.pas); await sonner(j); await attendreSuite(page, { k: 0 });
    // peser : trop, puis juste
    t = await lire(page); await toucher(j, '.cu .plus', 5); await toucher(j, '.cu .plus');
    ok((await lire(page)).s.v === 500, 'peser : la balance s’arrête à 500 g');
    await sonner(j); ok(/trop/.test((await lire(page)).aide), 'peser : trop → aide');
    await toucher(j, '.cu .moins', (500 - t.e.cible) / 100); await sonner(j); await attendreSuite(page, { k: 1 });
    // la fraction : mauvais nombre de parts, puis trop de parts données
    t = await lire(page);
    await toucher(j, '.couteau', 2); await toucher(j, '.ami.moi .tete'); await sonner(j);
    ok(/pense à couper en 2 parts/.test((await lire(page)).aide), 'fraction : 3 parts pour une moitié → « pense à couper en 2 parts égales »');
    await sonner(j); ok(await page.locator('.surplanche .guide path').count() === 2, 'fraction : deuxième erreur → les pointillés montrent où couper');
    await toucher(j, '.couteau'); t = await lire(page); ok(t.s.parts === 4 && t.s.a[0] === 0, 'fraction : recouper reprend toutes les parts');
    await toucher(j, '.ami.moi .tete', 3); await sonner(j); await sonner(j);
    ok(/la moitié de 4 parts, cela fait 2 parts/.test((await lire(page)).aide) && await page.locator('.surplanche .guide .zone').count() === 2, 'fraction : 3 parts sur 4 pour une moitié → « la moitié de 4 parts, cela fait 2 parts », en couleurs');
    m = await mesurerPose(page); ok(!m.length, 'fraction avec aide : ' + m.join(' ; '));
    // reprendre une part : la toucher dans l'assiette, ou la faire glisser vers la planche
    b = await page.locator('.ami.moi .assiette .part[data-prise]').first().boundingBox();
    ok(b.width >= MIN - 0.5 && b.height >= MIN - 0.5, 'fraction : une part dans l’assiette offre ' + MIN + ' px au doigt (' + Math.round(b.width) + '×' + Math.round(b.height) + ')');
    await page.mouse.click(b.x + b.width / 2, b.y + b.height / 2);
    ok((await lire(page)).s.a[0] === 2, 'fraction : toucher une part dans l’assiette la remet sur la planche');
    await sonner(j); await attendreSuite(page, { k: 2 });
    ok(await ecran(page) === 'fete', 'fraction : 2 parts sur 4 valent bien la moitié');
    // double : l'aide dessine le calcul
    await toucher(j, '#versvitrine'); await entrer(j, 7, 6);
    t = await lire(page); await sonner(j);
    ok(/deux fois la même chose/.test((await lire(page)).aide) && await page.locator('.schema .bande').count() === 2, 'double : première aide → deux bandes égales');
    await sonner(j); ok(new RegExp('Le double de ' + t.e.base + ', c’est ' + t.e.base * 2).test((await lire(page)).aide) && /\d/.test(await page.locator('.trou').textContent()), 'double : deuxième aide → le résultat est écrit');
    await page.evaluate(function () { var b = document.querySelector('.boite button.un'); b.click(); b.click(); b.click(); });
    ok((await lire(page)).s.v === 1, 'compter : trois clics sur le même œuf n’en prennent qu’un');
    m = await mesurerPose(page); ok(!m.length, 'double avec aide : ' + m.join(' ; '));
    sansErreur(j, 'erreurs 7 ans'); await j.ctx.close();
  },
  'retour en pleine recette, touches très rapides, rechargement': async function (nav, base) {
    var j = await ouvrir(nav, base, { tout: true }), page = j.page, t;
    // six touches d'un coup sur une case : une seule recette commence
    await toucher(j, '#age4');
    await page.evaluate(function () { var c = document.querySelector('.case[data-i="1"]'); for (var i = 0; i < 6; i++) c.click(); });
    t = await lire(page); ok(t.ecran === 'jeu' && t.k === 0, 'six touches sur une case : la recette commence une fois');
    // la dernière étape (les bocaux) : bonne réponse puis retour immédiat → pas de fête fantôme, rien de noté
    await avancer(j, 4, 1, 2); t = await lire(page);
    await page.evaluate(function (bon) { document.querySelector('.bocal[data-geste="' + bon + '"]').click(); document.getElementById('maison').click(); }, bonBocal(t.e));
    await pause(page, 3500); t = await lire(page);
    ok(t.ecran === 'vitrine', 'réponse juste puis retour aussitôt : on reste dans la vitrine (pas de fête fantôme) — écran ' + t.ecran);
    ok(!t.memo || t.memo.fait[4].indexOf('crepes') < 0, 'recette quittée avant la fin : rien n’est noté');
    // même chose avec la suite d'images, puis une autre recette lancée aussitôt
    await entrer(j, 4, 0); t = await lire(page);
    await page.evaluate(function (o) { o.forEach(function (g) { document.querySelector('.ing[data-geste="' + g + '"]').click(); }); document.getElementById('maison').click(); document.querySelector('.case[data-i="3"]').click(); }, t.e.ordre.slice(0, 1));
    await pause(page, 2500); t = await lire(page);
    ok(t.ecran === 'jeu' && t.k === 0 && t.s.fait === 0, 'retour pendant qu’un ingrédient vole, puis autre recette : elle commence proprement à l’étape 1');
    // la cloche martelée au moment de la réussite : une seule étape passe
    await toucher(j, '#maison'); await entrer(j, 4, 0); await avancer(j, 4, 0, 1); t = await lire(page);
    await toucher(j, '.cmd .plus', t.e.modele);
    await page.evaluate(function () { for (var i = 0; i < 8; i++) document.getElementById('pret').click(); });
    await attendreSuite(page, { k: 1 }); await pause(page, 1800);
    t = await lire(page); ok(t.k === 2 && t.ecran === 'jeu', 'huit coups de cloche : une seule étape passe (étape ' + (t.k + 1) + ')');
    await finir(j, 4, 0);
    await page.evaluate(function () { var b = document.getElementById('suivante'); for (var i = 0; i < 5; i++) b.click(); });
    t = await lire(page); ok(t.ecran === 'jeu' && t.k === 0 && await page.locator('#ou b').textContent() === 'Les crêpes', 'cinq touches sur « Recette suivante » : la recette 2, une fois');
    // rechargement en pleine recette : retour à l'accueil, ce qui était fini reste fini
    await avancer(j, 4, 1, 1); await page.reload();
    await page.waitForFunction(function () { return window.Patisserie && document.body.dataset.ecran === 'accueil'; });
    ok(await page.locator('#age4 .ou').textContent() === '1 / 10', 'rechargement en pleine recette : accueil, 1 / 10 gardé');
    // couper le son se retient
    await toucher(j, '#son'); await page.reload(); await page.waitForFunction(function () { return window.Patisserie; });
    ok(await page.locator('#son').getAttribute('aria-pressed') === 'true', 'le son coupé reste coupé après rechargement');
    ok(await page.locator('#retour').getAttribute('href') === '../jeux/', 'le lien retour mène à ../jeux/');
    sansErreur(j, 'retours et touches rapides'); await j.ctx.close();
  },
  'mémoire pleine (setItem lève)': async function (nav, base) {
    var j = await ouvrir(nav, base, { init: function () { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; } });
    await entrer(j, 4, 0); await finir(j, 4, 0);
    await toucher(j, '#suivante'); await finir(j, 4, 1);
    await toucher(j, '#versvitrine');
    ok(await j.page.locator('#compte').textContent() === '2 / 10', 'mémoire pleine : la partie continue, 2 / 10 le temps de la visite');
    sansErreur(j, 'mémoire pleine'); await j.ctx.close();
  },
  'mémoire interdite (localStorage lève)': async function (nav, base) {
    var j = await ouvrir(nav, base, { init: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('interdit', 'SecurityError'); } }); } });
    await entrer(j, 7, 0); await finir(j, 7, 0);
    await toucher(j, '#son'); await toucher(j, '#versvitrine');
    ok(await j.page.locator('#compte').textContent() === '1 / 10', 'mémoire interdite : la partie continue');
    sansErreur(j, 'mémoire interdite'); await j.ctx.close();
  },
  'sans paquet.js, puis avec': async function (nav, base) {
    var quatre = ['sables', 'crepes', 'yaourt', 'muffins'], raison = 'patisserie-4-etagere-1';
    var j = await ouvrir(nav, base, { sansPaquet: true, memo: { fait: { 4: quatre, 7: [] }, paquets: {}, muet: false } }), t;
    ok(await j.page.evaluate(function () { return typeof window.Paquet; }) === 'undefined', 'paquet.js est bien absent');
    await entrer(j, 4, 4); await finir(j, 4, 4);
    ok(await j.page.locator('.cadeau').isVisible() && await j.page.locator('.cadeau a').count() === 0, 'sans paquet.js : l’étagère est fêtée, sans lien vers un paquet');
    t = await lire(j.page); ok(t.memo.fait[4].length === 5 && !t.memo.paquets[raison], 'sans paquet.js : le paquet n’est pas noté comme donné');
    sansErreur(j, 'sans paquet.js');
    var memo = JSON.stringify(t.memo); await j.ctx.close();
    // plus tard, sur le site entier : l'enfant refait un gâteau de l'étagère et reçoit enfin son paquet, une seule fois
    j = await ouvrir(nav, base, { memo: memo });
    await entrer(j, 4, 2); await finir(j, 4, 2);
    ok(await j.page.locator('.cadeau a').getAttribute('href').catch(function () { return ''; }).then(function (h) { return /cartes\/index\.html\?age=4$/.test(h || ''); }), 'avec paquet.js ensuite : le paquet est offert, avec son lien vers l’album');
    t = await lire(j.page); ok(t.memo.paquets[raison] === 1, 'le paquet est noté');
    var alb = await j.page.evaluate(function () { return JSON.parse(localStorage.getItem('cartes-album-4')); });
    ok(alb.paquets === 1 && alb.recus[raison] === 1, 'Paquet.donner(\'4\', \'' + raison + '\') a posé un paquet dans l’album');
    await toucher(j, '#versvitrine'); await entrer(j, 4, 2); await finir(j, 4, 2);
    ok(await j.page.locator('.cadeau').count() === 0, 'le même gâteau refait : pas de second paquet');
    alb = await j.page.evaluate(function () { return JSON.parse(localStorage.getItem('cartes-album-4')); }); ok(alb.paquets === 1, 'un seul paquet dans l’album');
    sansErreur(j, 'avec paquet.js'); await j.ctx.close();
  },
  'sans voix (speechSynthesis absent)': async function (nav, base) {
    var j = await ouvrir(nav, base, { init: function () { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); delete window.SpeechSynthesisUtterance; } });
    ok(await j.page.evaluate(function () { return !window.speechSynthesis; }), 'speechSynthesis est bien absent');
    await entrer(j, 4, 0); await toucher(j, '#redire'); await toucher(j, '.ing'); await toucher(j, '#redire'); await pause(j.page, 900);
    await finir(j, 4, 0); await toucher(j, '#son', 2);
    sansErreur(j, 'sans voix'); await j.ctx.close();
  },
  'ce que dit la souris (voix)': async function (nav, base) {
    var j = await ouvrir(nav, base, { tout: true, init: function () {
      window.__dit = [];
      window.SpeechSynthesisUtterance = function (t) { this.text = t; };
      Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { speak: function (u) { window.__dit.push(u.text); }, cancel: function () {}, getVoices: function () { return []; }, addEventListener: function () {} } });
    } }), page = j.page, d;
    function dits() { return page.evaluate(function () { var d = window.__dit; window.__dit = []; return d; }); }
    await toucher(j, '#age4'); await pause(page, 400); d = await dits(); ok(/Bienvenue dans ma pâtisserie/.test(d.join(' ')), '4 ans : la vitrine est annoncée à voix haute');
    await toucher(j, '.case[data-i="0"]'); d = await dits(); ok(/Suis la recette/.test(d.join(' ')), '4 ans : la consigne est dite');
    await toucher(j, '#redire'); d = await dits(); ok(d.length === 1 && /Suis la recette/.test(d[0]), 'le bouton micro redit la consigne');
    await avancer(j, 4, 0, 1); d = await dits();
    ok(/Fais une pile .* que la mienne\. Quand tu as fini, sonne la cloche/.test(d[d.length - 1]), '4 ans : la première fois, la souris dit de sonner la cloche — « ' + d[d.length - 1] + ' »');
    await sonner(j); await dits(); await toucher(j, '#redire'); d = await dits();
    ok(/que la mienne.*Ajoutes-en/.test(d[0]), 'le bouton micro redit aussi l’aide affichée');
    await toucher(j, '#maison'); await toucher(j, '#maison'); await toucher(j, '#age7'); await toucher(j, '.case[data-i="6"]'); d = await dits();
    ok(/La recette est pour 2 personnes\. Aujourd’hui, on la fait pour 4\./.test(d.join(' ')), '7 ans : « La recette est pour 2 personnes. Aujourd’hui, on la fait pour 4. »');
    await avancer(j, 7, 6, 1); d = await dits();
    ok(/\d+ grammes de farine/.test(d[d.length - 1]) && !/ g /.test(d[d.length - 1]), 'les grammes sont dits en toutes lettres — « ' + d[d.length - 1] + ' »');
    await avancer(j, 7, 6, 2); d = await dits(); ok(/\d+ millilitres de lait/.test(d[d.length - 1]), 'les millilitres aussi');
    d = (await dits()).concat(d); ok(!d.some(function (x) { return /<|>|&nbsp;|undefined/.test(x); }), 'rien de technique n’est prononcé');
    sansErreur(j, 'voix'); await j.ctx.close();
  },
  'une sauvegarde d’avant, et des sauvegardes abîmées': async function (nav, base) {
    // telle que l'écrivait la première version du jeu
    var ancienne = '{"fait":{"4":["sables","crepes"],"7":["cookies"]},"paquets":{"patisserie-4-etagere-1":1},"muet":true}';
    var j = await ouvrir(nav, base, { memo: ancienne }), page = j.page, t;
    ok(await page.locator('#age4 .ou').textContent() === '2 / 10' && await page.locator('#age7 .ou').textContent() === '1 / 10', 'ancienne sauvegarde : 2 / 10 et 1 / 10');
    ok(await page.locator('#son').getAttribute('aria-pressed') === 'true', 'ancienne sauvegarde : le son coupé est retenu');
    await toucher(j, '#age4');
    ok(await page.locator('.case.fait').count() === 2 && await page.locator('.case.prochain').getAttribute('data-i') === '2' && await page.locator('.case[data-i="3"].libre').isEnabled() && await page.locator('.case.ferme, .case:disabled').count() === 0, 'ancienne sauvegarde : deux gâteaux en vitrine, le troisième conseillé, les autres ouverts aussi');
    await entrer(j, 4, 2); await finir(j, 4, 2); t = await lire(page);
    ok(JSON.stringify(Object.keys(t.memo).sort()) === '["fait","muet","paquets"]' && JSON.stringify(t.memo.fait) === '{"4":["sables","crepes","yaourt"],"7":["cookies"]}' && t.memo.paquets['patisserie-4-etagere-1'] === 1 && t.memo.muet === true,
      'après une recette, la sauvegarde garde la même forme : ' + JSON.stringify(t.memo));
    sansErreur(j, 'ancienne sauvegarde'); await j.ctx.close();
    var abimees = ['pas du json', '{"fait":{"4":"x","7":[1,"cookies","cookies","nimporte",null]},"paquets":"oui","muet":0}', '[]', 'null', '{"fait":null,"paquets":[1,2]}', '{"fait":{"4":{"length":3}}}'];
    for (var n = 0; n < abimees.length; n++) {
      j = await ouvrir(nav, base, { memo: abimees[n] });
      ok(await j.page.locator('#age4 .ou').textContent() === '0 / 10' && await j.page.locator('#age7 .ou').textContent() === (n === 1 ? '1 / 10' : '0 / 10'), 'sauvegarde abîmée « ' + abimees[n].slice(0, 30) + ' » : le jeu démarre quand même');
      await entrer(j, 7, 0); await finir(j, 7, 0);
      sansErreur(j, 'sauvegarde abîmée ' + n); await j.ctx.close();
    }
  },
  'les parties ne se ressemblent pas': async function (nav, base) {
    var j = await ouvrir(nav, base, { tout: true, calme: true }), page = j.page, vus = { etal: {}, pile: {}, bocal: {}, verser: {}, amis: {} }, t, n;
    await toucher(j, '#age4');
    for (n = 0; n < 14; n++) {
      await toucher(j, '.case[data-i="3"]'); t = await lire(page); vus.etal[t.e.etal.join()] = 1;
      await avancer(j, 4, 3, 1); t = await lire(page); vus.pile[t.e.modele] = 1;
      await avancer(j, 4, 3, 2); t = await lire(page); vus.amis[t.e.amis.join()] = 1;
      await toucher(j, '#maison');
    }
    ok(Object.keys(vus.etal).length > 3, 'l’étal change de place d’une partie à l’autre (' + Object.keys(vus.etal).length + ' dispositions sur 14)');
    ok(Object.keys(vus.pile).length > 1, 'la pile modèle change (' + Object.keys(vus.pile) + ')');
    ok(Object.keys(vus.amis).length > 1, 'les amis changent (' + Object.keys(vus.amis).length + ' tablées)');
    await toucher(j, '#maison'); await toucher(j, '#age7');
    for (n = 0; n < 14; n++) { await toucher(j, '.case[data-i="1"]'); t = await lire(page); vus.verser[t.e.cible] = 1; await toucher(j, '#maison'); }
    ok(Object.keys(vus.verser).length > 1, 'la quantité à verser change (' + Object.keys(vus.verser) + ' mL)');
    sansErreur(j, 'variété'); await j.ctx.close();
  }
};
suites = async function (nav, base) {
  dit('\n3. Comme un enfant : erreurs, doigts pressés, pannes, anciennes sauvegardes');
  for (var nom in SCENES) {
    if (typeof SCENE === 'string' && nom.indexOf(SCENE) < 0) continue;
    var n = echecs.length;
    try { await SCENES[nom](nav, base); } catch (e) { ok(false, nom + ' : arrêt — ' + String(e.stack || e).split('\n').slice(0, 4).join(' / ')); }
    dit('  ' + (echecs.length === n ? '✓' : '✗') + ' ' + nom);
  }
};

module.exports = { servir: servir, ouvrir: ouvrir, toucher: toucher, jouerRecette: jouerRecette, etapeEnCours: etapeEnCours, attendreSuite: attendreSuite, faire: faire, mesurer: mesurer, ecran: ecran, TAILLES: TAILLES, bonBocal: bonBocal };

async function principal() {
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port + '/';
  var nav = await chromium.launch(), t0 = Date.now();
  try {
    dit('Serveur : ' + base + '  (racine ' + RACINE + ')');
    dit('\n1. Toutes les recettes, 4 ans puis 7 ans, avec les animations (1180x820, souris)');
    if (!SEUL && !SANS12 && (!PARTIE || /^anime/.test(PARTIE))) await parcours(nav, base, TAILLES[0], { age: PARTIE ? +PARTIE.slice(5) : 0, calme: false, tactile: false, mesure: false });
    dit('\n2. Toutes les recettes à chaque taille, au doigt : cibles >= ' + MIN + ' px, rien hors écran, pas de débordement');
    var tailles = PARTIE ? TAILLES.filter(function (x) { return x.join('x') === PARTIE; }) : VITE ? TAILLES.slice(0, 1) : TAILLES;
    for (var t = 0; t < tailles.length && !SEUL && !SANS12; t++) { var n = echecs.length; await parcours(nav, base, tailles[t], { calme: true, tactile: true, mesure: true }); dit('  ' + tailles[t].join('x') + ' : ' + (echecs.length === n ? 'bon' : (echecs.length - n) + ' défaut(s)')); }
    if (typeof suites === 'function' && !SEUL && (!PARTIE || PARTIE === 'suites')) await suites(nav, base);
    if (PERF) await mesuresPerf(nav, base);
  } catch (e) { ok(false, 'l’essai s’est arrêté : ' + (e.stack || e)); }
  await nav.close(); srv.close();
  dit('\n' + faits + ' contrôles en ' + Math.round((Date.now() - t0) / 1000) + ' s' + (CAPTURES ? ', ' + nCapture + ' captures dans ' + CAPTURES : ''));
  if (echecs.length) { dit(echecs.length + ' ÉCHEC(S) :\n - ' + echecs.join('\n - ')); process.exit(1); }
  dit('Tout est bon.');
}
if (require.main === module) principal();
