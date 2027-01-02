// Joue réellement « La chasse aux mots » dans Chromium (Playwright), au toucher : toutes les missions des six étapes, avec une erreur voulue au début de chaque mission (pour lire l'aide),
// puis des épreuves (double toucher, deux doigts, sauvegarde abîmée, stockage interdit, pas de voix, pas de paquet de cartes, rechargement, mouvement réduit, son coupé). Sort avec le code 1 à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   node jeu-orthographe/outils/jouer.js [dossier des captures]      options : --anglais (l'orthographe de l'anglais)  --etapes=0,3  --vite (une taille)  --taille=390x844  --sans-epreuves  --sans-parcours
// Deux étapes sont jouées à la fois. L'adresse du jeu se change avec JEU_URL.
// node jeu-orthographe/outils/jouer.js --mesure   : fluidité, processeur ralenti 4 fois (JSON sur la sortie standard)
'use strict';
var fs = require('fs'), path = require('path');
var URL_JEU = process.env.JEU_URL || 'http://localhost:8811/jeu-orthographe/';
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var args = process.argv.slice(2), dossier = args.filter(function (a) { return a[0] !== '-'; })[0] || '';
var uneTaille = (args.filter(function (a) { return /^--taille=/.test(a); })[0] || '').slice(9);
if (uneTaille) TAILLES = [uneTaille.split('x').map(Number)]; else if (args.indexOf('--vite') >= 0) TAILLES = [TAILLES[0]];
var ANGLAIS = args.indexOf('--anglais') >= 0, ETAPES = ((args.filter(function (a) { return /^--etapes=/.test(a); })[0] || '').slice(9) || '0,1,2,3,4,5').split(',').map(Number), mains = require('./mains.js');
var soucis = [];
function souci(t) { if (soucis.indexOf(t) < 0) { soucis.push(t); console.error('  !! ' + t); } }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

async function ouvrir(nav, o) {
  o = o || {};
  var ctx = await nav.newContext({ viewport: { width: o.w || 1180, height: o.h || 820 }, deviceScaleFactor: 1, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var p = await ctx.newPage(); p.erreurs = [];
  p.on('pageerror', function (e) { p.erreurs.push('exception : ' + e.message); });
  p.on('console', function (m) { if (m.type() === 'error' && !/Failed to load resource|net::ERR/i.test(m.text())) p.erreurs.push('console : ' + m.text()); });
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  if (o.sansPaquet) await ctx.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  if (ANGLAIS) await p.addInitScript(function () { try { localStorage.setItem('joueurs-langue', '{"l":"en"}'); } catch (e) { /* stockage interdit */ } });
  if (o.avant) await p.addInitScript(o.avant, o.arg);
  await p.goto(URL_JEU, { waitUntil: 'load' }); await pause(150);
  return p;
}
async function fermer(p, ou) { p.erreurs.forEach(function (e) { souci(ou + ' : ' + e); }); await p.context().close(); }
function etat(p) { return p.evaluate(function () { return window.Chasse.etat(); }); }

// ce qu'un œil verrait : débordement, bouton hors écran ou trop petit, texte coupé
async function inspecter(p, ou) {
  var l = await p.evaluate(function () {
    var r = [], W = innerWidth, H = innerHeight, de = document.documentElement;
    if (de.scrollWidth > W + 1) r.push('la page déborde en largeur (' + de.scrollWidth + ' > ' + W + ')');
    if (de.scrollHeight > H + 1) r.push('la page déborde en hauteur (' + de.scrollHeight + ' > ' + H + ')');
    function vu(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && +s.opacity > 0.05; }
    Array.prototype.forEach.call(document.querySelectorAll('button, a'), function (e) {
      if (!vu(e) || e.closest('[hidden]')) return;
      var b = e.getBoundingClientRect(), nom = e.id ? '#' + e.id : '.' + String(e.className).split(' ')[0];
      if (b.left < -4 || b.top < -4 || b.right > W + 4 || b.bottom > H + 4) r.push(nom + ' sort de l’écran (' + [b.left, b.top, b.right, b.bottom].map(Math.round) + ')');
      // huit cases côte à côte sur un téléphone : 39 × 48 px au moins
      if (Math.round(Math.min(b.width, b.height)) < 44 && !(e.classList.contains('case') && b.width > 38 && b.height >= 47)) r.push(nom + ' : cible de ' + Math.round(b.width) + ' × ' + Math.round(b.height) + ' px');
    });
    Array.prototype.forEach.call(document.querySelectorAll('main p, main b, main span, main h1, main h2, .tuile, .case, #bravo p, #bravo h2, #bravo a, #bravo button'), function (e) {
      if (!vu(e) || e.closest('[hidden]') || !e.textContent.trim()) return;
      var s = getComputedStyle(e), b = e.getBoundingClientRect();
      if ((s.overflowX !== 'visible' || s.overflowY !== 'visible') && (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + 2)) r.push('texte coupé : « ' + e.textContent.trim().slice(0, 40) + ' »');
      if (b.width && (b.right > W + 1 || b.left < -1 || b.bottom > H + 1)) r.push('texte hors écran : « ' + e.textContent.trim().slice(0, 40) + ' »');
      // un texte qui dépasse de sa carte
      var c = e.closest('button, #bulle, .carton');
      if (c && c !== e) { var cb = c.getBoundingClientRect(); if (b.right > cb.right + 2 || b.left < cb.left - 2 || b.bottom > cb.bottom + 3 || b.top < cb.top - 3) r.push('texte qui dépasse de sa carte : « ' + e.textContent.trim().slice(0, 40) + ' »'); }
    });
    return r;
  });
  l.forEach(function (x) { souci(ou + ' : ' + x); });
}
async function toucher(p, sel, ou) {
  var h = typeof sel === 'string' ? p.locator(sel).first() : sel;
  try { await h.waitFor({ state: 'visible', timeout: 6000 }); } catch (e) { souci(ou + ' : cible introuvable ' + sel); return false; }
  var b = await h.boundingBox(); if (!b) { souci(ou + ' : cible sans boîte ' + sel); return false; }
  await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); return true;
}
async function glisserVers(p, de, vers) {
  var a = await p.locator(de).first().boundingBox(), b = await p.locator(vers).first().boundingBox();
  var x0 = a.x + a.width / 2, y0 = a.y + a.height / 2, x1 = b.x + b.width / 2, y1 = b.y + b.height / 2;
  await p.mouse.move(x0, y0); await p.mouse.down();
  for (var k = 1; k <= 6; k++) await p.mouse.move(x0 + (x1 - x0) * k / 6, y0 + (y1 - y0) * k / 6);
  await p.mouse.up();
}
async function attendre(p, f, ms, ou, quoi) {
  var t0 = Date.now(), e;
  while (Date.now() - t0 < ms) { e = await etat(p); if (f(e)) return e; await pause(60); }
  souci(ou + ' : ' + quoi + ' (bloqué : ' + JSON.stringify(e) + ')'); throw new Error('bloqué');
}

// une question : une erreur volontaire si demandé (pour lire l'aide), puis la bonne réponse, puis « Question suivante »
async function tour(p, ou, fauter, vues) {
  var e = await attendre(p, function (x) { return x.bravo || (x.ecran === 'jeu' && x.q && !x.fini); }, 9000, ou, 'la question n’arrive pas');
  if (e.bravo) return e;
  var q = e.q, consigne = await p.locator('#consigne').textContent(), fautes = e.fautes;
  ou += ' [' + q.t + ' ' + (q.cle || q.mot || q.ecrit || q.texte || q.lettre || q.avant + q.bon) + ']';
  if (vues) vues[q.t + ' ' + (q.cle || q.mot || q.ecrit || q.texte || q.lettre || '') + (q.avant || '') + '|' + (q.apres || '')] = 1;
  if (!consigne.trim()) souci(ou + ' : consigne vide');
  await pause(300); await inspecter(p, ou);
  async function aideLue(quoi) {
    await pause(500); var a = await p.locator('#consigne').textContent(), g = await p.locator('#bulle').getAttribute('data-genre'), x = await etat(p);
    if (g !== 'aide' || a.length < 15 || a === consigne) souci(ou + ' : pas d’aide qui explique après ' + quoi + ' (« ' + a + ' »)');
    if (x.fini || x.fautes <= fautes) souci(ou + ' : une erreur n’est pas comptée');
    await inspecter(p, ou + ' (aide)');
  }
  await mains.repondre(p, fauter, function (page, sel) { return toucher(page, sel, ou); }, function () { return aideLue('une erreur'); });
  await attendre(p, function (x) { return x.fini; }, 5000, ou, 'la bonne réponse n’est pas reconnue');
  var b = await p.locator('#consigne').textContent();
  if (b.length < 15 || (await p.locator('#bulle').getAttribute('data-genre')) !== 'bravo') souci(ou + ' : rien à retenir après la réussite (« ' + b + ' »)');
  await pause(400); await inspecter(p, ou + ' (explication)');
  await toucher(p, '#suivant', ou); await pause(120);
  return etat(p);
}
async function mission(p, age, i, ou, capture, vues) {
  await toucher(p, '#missions li:nth-child(' + (i + 1) + ') .mission', ou);
  var e, n = 0;
  do {
    if (n === 1 && capture) { await pause(500); await capture('jeu'); }
    e = await tour(p, ou, n === 0, vues); n++;
    if (n > 30) { souci(ou + ' : mission sans fin'); throw new Error('sans fin'); }
  } while (!e.bravo);
  await pause(500); await inspecter(p, ou + ' (bravo)');
  return n;
}
async function versEtape(p, k, ou) { await toucher(p, '.age[data-age="' + (k ? 7 : 4) + '"]', ou); await pause(300); await toucher(p, '.marche[data-m="' + k + '"]', ou); await pause(300); }
async function parcours(nav, w, h, k) {
  var ou0 = (ANGLAIS ? 'step ' : 'étape ') + k + ' ' + w + '×' + h, p = await ouvrir(nav, { w: w, h: h }), vues = {}, ids;
  function cap(nom) { return dossier ? p.screenshot({ path: path.join(dossier, w + 'x' + h + '-' + k + '-' + nom + '.png') }) : Promise.resolve(); }
  try {
    await inspecter(p, ou0 + ' accueil'); if (k === ETAPES[0]) await cap('accueil');
    await versEtape(p, k, ou0); await inspecter(p, ou0 + ' missions'); await cap('carte');
    ids = await p.evaluate(function (k) { return Chasse.marches[k].map(function (m) { return m.serie + '-' + m.id; }); }, k);
    if (await p.locator('#missions .mission').count() !== ids.length || await p.locator('.mission.prochain').count() !== 1) souci(ou0 + ' : missions ou conseil absents');
    for (var i = 0; i < ids.length; i++) {
      var ou = ou0 + ' ' + ids[i], ii = i; await p.locator('#missions li:nth-child(' + (i + 1) + ')').scrollIntoViewIfNeeded();
      await mission(p, k, i, ou, function (n) { return cap('m' + String(ii + 1).padStart(2, '0') + '-' + n); }, vues);
      if (i === 0 || i === ids.length - 1) await cap('bravo' + (i + 1));
      if (!(await p.locator('#paquet').isVisible())) souci(ou + ' : pas de paquet de cartes offert');
      await toucher(p, '#versCarte', ou); await pause(250);
    }
    await cap('carte-finie');
    var mem = await p.evaluate(function () { return JSON.parse(localStorage.getItem('chasse-aux-mots')); });
    ids.forEach(function (x) { if (!(mem.p[x.charAt(0)][x.slice(2)] >= 1)) souci(ou0 + ' : sauvegarde incomplète, ' + x); });
    await p.reload(); await pause(300); await versEtape(p, k, ou0);
    if (await p.locator('#missions .mission.fait').count() !== ids.length || !await p.locator('.marche.ici.faite').count()) souci(ou0 + ' : étoiles perdues au rechargement');
    await mission(p, k, 0, ou0 + ' (rejouée)');
    if (await p.locator('#paquet').isVisible()) souci(ou0 + ' : un second paquet pour la même mission');
  } catch (e) { souci(ou0 + ' : ' + e.message); if (dossier) await cap('ECHEC'); }
  await fermer(p, ou0);
  return Object.keys(vues).length;
}

/* ───────────── épreuves ───────────── */
async function epreuves(nav) {
  var LETTRE = '#missions li:nth-child(' + (ANGLAIS ? 9 : 7) + ') .mission';      // « La première lettre »
  var p, e, ou, b;
  // 1. double toucher sur la bonne réponse, puis sur « suivant » : une seule question passée ; à la dernière, la fête reste ouverte
  ou = 'double toucher'; p = await ouvrir(nav, {});
  await toucher(p, '.age[data-age="4"]', ou); await pause(200); await toucher(p, LETTRE, ou); await pause(300);
  var X = await p.evaluate(function () { var o = {}, L = Chasse.anglais ? Mots.EN.LEX : Mots.LEX; Object.keys(L).forEach(function (k) { o[k] = Chasse.anglais ? L[k].mot.charAt(0) : L[k].mot.charAt(0).toUpperCase(); }); return o; });
  var NB = 4 + (ANGLAIS ? 0 : 1); for (var k = 0; k < NB; k++) {
    e = await etat(p); b = await p.locator('.choix .rep[data-v="' + X[e.q.mot] + '"]').boundingBox(); await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20); await pause(150);
    b = await p.locator('#suivant').boundingBox(); await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20); await pause(250);
    e = await etat(p); if (k < NB - 1 && (e.qi !== k + 1 || e.bravo)) souci(ou + ' : après la question ' + (k + 1) + ', ' + JSON.stringify([e.qi, e.bravo]));
  }
  if (!e.bravo) souci(ou + ' sur le dernier « suivant » : la fête a disparu');
  await toucher(p, '#versCarte', ou); await pause(200);
  // 2. deux doigts en même temps : la bonne et une mauvaise réponse
  await toucher(p, LETTRE, ou); await pause(300); e = await etat(p);
  var c = await p.context().newCDPSession(p), bon = await p.locator('.choix .rep[data-v="' + X[e.q.mot] + '"]').boundingBox(), faux = await p.locator('.choix .rep:not([data-v="' + X[e.q.mot] + '"])').first().boundingBox();
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: faux.x + 30, y: faux.y + 30, id: 1 }, { x: bon.x + 30, y: bon.y + 30, id: 2 }] });
  await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(300);
  e = await etat(p); if (e.qi !== 0 || e.ecran !== 'jeu') souci('deux doigts : ' + JSON.stringify(e));
  // 3. retour aux missions en pleine question, puis relance : on repart du début
  await toucher(p, '#maison', 'retour'); await pause(200); await toucher(p, LETTRE, 'retour'); await pause(1200);
  e = await etat(p); if (e.ecran !== 'jeu' || e.qi !== 0 || e.fini) souci('retour en cours de question : ' + JSON.stringify(e));
  // 4. son coupé : gardé après rechargement
  await toucher(p, '#son', 'son'); await p.reload(); await pause(200);
  if (await p.locator('#son').getAttribute('aria-pressed') !== 'true') souci('son coupé non gardé');
  await fermer(p, 'double toucher');
  // 6. sauvegardes abîmées
  var abimes = ['{', 'null', '[]', '42', '"x"', '{"p":null}', '{"p":{"4":7,"7":"x"}}', '{"p":{"4":{"lettre":"abc","debut":-3},"7":{"ecrire":99}},"son":"non"}', '{"p":{"4":{"lettre":2}}}'];
  for (k = 0; k < abimes.length; k++) {
    ou = 'sauvegarde abîmée ' + abimes[k];
    p = await ouvrir(nav, { avant: function (v) { try { if (!sessionStorage.getItem('pose')) { localStorage.setItem('chasse-aux-mots', v); sessionStorage.setItem('pose', '1'); } } catch (e) { /* rien */ } }, arg: abimes[k] });
    try {
      for (var age = 4; age <= 7; age += 3) {
        await toucher(p, '.age[data-age="' + age + '"]', ou); await pause(150);
        if (!(await p.locator('#missions .mission:not(.ferme)').count())) souci(ou + ' : aucune mission ouverte à ' + age + ' ans');
        if (age === 7) { await mission(p, 7, 0, ou); await toucher(p, '#versCarte', ou); await pause(150); }
        await toucher(p, '#maison', ou); await pause(150);
      }
    } catch (err) { souci(ou + ' : ' + err.message); }
    await fermer(p, ou);
  }
  // 7. stockage interdit, pas de voix, pas de son, pas de paquet de cartes, mouvement réduit : une mission entière quand même
  var cas = [
    ['stockage interdit', { avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } }],
    ['sans voix ni son', { avant: function () { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined }); } catch (e) { /* rien */ } window.AudioContext = undefined; window.webkitAudioContext = undefined; } }],
    ['voix qui plante', { avant: function () { window.SpeechSynthesisUtterance = function () { throw new Error('non'); }; } }],
    ['sans paquet.js', { sansPaquet: true }],
    ['mouvement réduit', { calme: true }]
  ];
  for (k = 0; k < cas.length; k++) {
    ou = cas[k][0]; p = await ouvrir(nav, cas[k][1]);
    try {
      await toucher(p, '.age[data-age="4"]', ou); await pause(200); await mission(p, 4, 0, ou);
      if (ou === 'sans paquet.js' && await p.locator('#paquet').isVisible()) souci(ou + ' : lien vers un paquet qui n’existe pas');
      if (ou === 'mouvement réduit') { var anim = await p.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).length; }); if (anim) souci(ou + ' : ' + anim + ' animation(s) tournent encore'); }
      await toucher(p, '#continuer', ou); await pause(300); e = await etat(p); if (e.ecran !== 'jeu') souci(ou + ' : mission suivante non lancée');
    } catch (err) { souci(ou + ' : ' + err.message); }
    await fermer(p, ou);
  }
  // 8. lien retour
  p = await ouvrir(nav, {}); if (await p.locator('#retour').getAttribute('href') !== '../jeux/') souci('lien retour changé'); await fermer(p, 'retour');
}

/* ───────────── fluidité ───────────── */
async function mesure(nav) {
  var p = await ouvrir(nav, { avant: function () {
    var S = window.__s = { im: [], lt: [] };
    try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (x) { S.lt.push(x.duration); }); }).observe({ entryTypes: ['longtask'] }); } catch (e) { /* rien */ }
    (function f(t) { S.im.push(t); requestAnimationFrame(f); })(0);
    S.guet = function () { return new Promise(function (ok) { var t0 = 0; addEventListener('pointerdown', function h(e) { t0 = performance.now(); removeEventListener('pointerdown', h, true); }, true);
      var mo = new MutationObserver(function () { if (!t0) return; mo.disconnect(); requestAnimationFrame(function () { ok(performance.now() - t0); }); });
      mo.observe(document.body, { subtree: true, childList: true, attributes: true, characterData: true }); setTimeout(function () { ok(null); }, 3000); }); };
  } });
  var c = await p.context().newCDPSession(p), R = {};
  await c.send('Performance.enable'); await c.send('Emulation.setCPUThrottlingRate', { rate: 4 });
  async function compteurs() { var o = {}; (await c.send('Performance.getMetrics')).metrics.forEach(function (x) { o[x.name] = x.value; }); return o; }
  function r2(x) { return Math.round(x * 100) / 100; }
  async function scene(nom, action, ms) {
    var a = await compteurs(); await p.evaluate(function () { window.__s.im = []; window.__s.lt = []; });
    if (action) await action(); await pause(ms || 3000);
    var s = await p.evaluate(function () { return window.__s; }), b = await compteurs(), ec = [], n = Math.max(1, s.im.length);
    for (var k = 1; k < s.im.length; k++) ec.push(s.im[k] - s.im[k - 1]);
    ec.sort(function (x, y) { return x - y; });
    R[nom] = { images: s.im.length, scriptParImageMs: r2(1000 * (b.ScriptDuration - a.ScriptDuration) / n), styleEtMiseEnPageParImageMs: r2(1000 * (b.RecalcStyleDuration - a.RecalcStyleDuration + b.LayoutDuration - a.LayoutDuration) / n),
      filOccupePourCent: r2(100 * (b.TaskDuration - a.TaskDuration) / ((ms || 3000) / 1000)), ecart95Ms: r2(ec[Math.floor(ec.length * 0.95)] || 0), longuesTaches: s.lt.length, plusLongueMs: Math.round(Math.max.apply(null, s.lt.concat(0))) };
  }
  async function reaction(nom, sel) {
    await pause(500); var b = await p.locator(sel).first().boundingBox();
    await p.evaluate(function () { window.__g = window.__s.guet(); });
    await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);
    R['toucher → ' + nom + ' (ms)'] = r2(await p.evaluate(function () { return window.__g; }));
  }
  await p.touchscreen.tap(600, 30); await scene('accueil');
  await reaction('missions', '.age[data-age="4"]'); await scene('missions');
  await reaction('jeu', '#missions li:nth-child(7) .mission'); await scene('en jeu, au repos');
  async function bonne() { var e = await etat(p); return '.choix .rep[data-v="' + (await p.evaluate(function (m) { return window.Mots.LEX[m].mot.charAt(0).toUpperCase(); }, e.q.mot)) + '"]'; }
  var B = await bonne(); await reaction('aide (erreur)', '.choix .rep:not(' + B.slice(B.indexOf('[')) + ')'); await scene('en jeu, aide affichée', null, 2000);
  await reaction('bravo (bonne réponse)', B); await scene('en jeu, explication', null, 2000);
  await toucher(p, '#suivant', 'mesure');
  for (var k = 0; k < 4; k++) { await pause(400); await toucher(p, await bonne(), 'mesure'); await pause(400); if (k < 3) await toucher(p, '#suivant', 'mesure'); }
  var bs = await p.locator('#suivant').boundingBox();
  await scene('fête', function () { return p.touchscreen.tap(bs.x + 20, bs.y + 20); }, 3500);
  await reaction('missions (depuis la fête)', '#versCarte');
  await fermer(p, 'mesure');
  process.stdout.write(JSON.stringify(R, null, 1) + '\n');
}

(async function () {
  var nav = await require('playwright').chromium.launch();
  if (args.indexOf('--mesure') >= 0) { await mesure(nav); await nav.close(); return; }
  if (dossier) fs.mkdirSync(dossier, { recursive: true });
  var travail = []; if (args.indexOf('--sans-parcours') < 0) TAILLES.forEach(function (T) { ETAPES.forEach(function (k) { travail.push([T, k]); }); });
  async function main() { var x; while ((x = travail.shift())) console.log('étape ' + x[1] + ', ' + x[0].join('×') + ' : ' + await parcours(nav, x[0][0], x[0][1], x[1]) + ' questions différentes jouées'); }
  await Promise.all([main(), main()]);
  if (args.indexOf('--sans-epreuves') < 0) await epreuves(nav);
  await nav.close();
  console.log(soucis.length ? soucis.length + ' anomalie(s)' : 'Tout est bon.');
  process.exit(soucis.length ? 1 : 0);
})();
