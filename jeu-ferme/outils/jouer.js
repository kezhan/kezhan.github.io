// Joue réellement « La ferme des quatre saisons » dans Chromium (Playwright), au toucher : toutes les missions des deux âges,
// à cinq tailles d'écran, avec une erreur volontaire au début de chaque mission (pour lire l'aide), puis des épreuves
// (double toucher, deux doigts, sauvegarde abîmée, stockage interdit, pas de voix, pas de paquet de cartes, rechargement,
// mouvement réduit, son coupé). Sort avec le code 1 à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   node jeu-ferme/outils/jouer.js [dossier des captures]      options : --vite (une taille)  --taille=390x844  --serie=9  --sans-epreuves  --sans-parcours
// node jeu-ferme/outils/jouer.js --mesure   : fluidité, processeur ralenti 4 fois (JSON sur la sortie standard)
'use strict';
var fs = require('fs'), path = require('path');
var URL_JEU = process.env.JEU_URL || 'http://localhost:8811/jeu-ferme/';
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var args = process.argv.slice(2), dossier = args.filter(function (a) { return a[0] !== '-'; })[0] || '';
var uneTaille = (args.filter(function (a) { return /^--taille=/.test(a); })[0] || '').slice(9);
if (uneTaille) TAILLES = [uneTaille.split('x').map(Number)]; else if (args.indexOf('--vite') >= 0) TAILLES = [TAILLES[0]];
var uneSerie = (args.filter(function (a) { return /^--serie=/.test(a); })[0] || '').slice(8);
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
  if (o.avant) await p.addInitScript(o.avant, o.arg);
  await p.goto(URL_JEU, { waitUntil: 'load' }); await pause(150);
  return p;
}
async function fermer(p, ou) { p.erreurs.forEach(function (e) { souci(ou + ' : ' + e); }); await p.context().close(); }
function etat(p) { return p.evaluate(function () { return window.Ferme.etat(); }); }

// ce qu'un œil verrait : débordement, bouton hors écran ou trop petit, texte coupé
async function inspecter(p, ou) {
  var l = await p.evaluate(function () {
    var r = [], W = innerWidth, H = innerHeight, de = document.documentElement;
    if (de.scrollWidth > W + 1) r.push('la page déborde en largeur (' + de.scrollWidth + ' > ' + W + ')');
    if (de.scrollHeight > H + 1) r.push('la page déborde en hauteur (' + de.scrollHeight + ' > ' + H + ')');
    function vu(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && +s.opacity > 0.05; }
    Array.prototype.forEach.call(document.querySelectorAll('button, a, [data-cible], .objet, .etape'), function (e) {
      if (!vu(e) || e.closest('[hidden]')) return;
      var b = e.getBoundingClientRect(), nom = e.id ? '#' + e.id : '.' + String(e.className).split(' ')[0];
      if (b.left < -4 || b.top < -4 || b.right > W + 4 || b.bottom > H + 4) r.push(nom + ' sort de l’écran (' + [b.left, b.top, b.right, b.bottom].map(Math.round) + ')');
      if (Math.round(Math.min(b.width, b.height)) < 44 && !e.classList.contains('pale')) r.push(nom + ' : cible de ' + Math.round(b.width) + ' × ' + Math.round(b.height) + ' px');
    });
    Array.prototype.forEach.call(document.querySelectorAll('main p, main b, main span, main h1, main h2, main th, main td, main i, #barre *'), function (e) {
      if (!vu(e) || e.closest('[hidden]') || !e.textContent.trim()) return;
      var s = getComputedStyle(e), b = e.getBoundingClientRect();
      if ((s.overflowX !== 'visible' || s.overflowY !== 'visible') && (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + 2)) r.push('texte coupé : « ' + e.textContent.trim().slice(0, 40) + ' »');
      if (b.width && (b.right > W + 1 || b.left < -1 || b.bottom > H + 1)) r.push('texte hors écran : « ' + e.textContent.trim().slice(0, 40) + ' »');
      // un texte qui dépasse de sa carte
      var c = e.closest('button, .sujet, .objet, #bulle');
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

// une manche : erreur volontaire si demandé, puis la bonne réponse
async function manche(p, ou, fauter, vues) {
  var e = await attendre(p, function (x) { return x.ecran === 'fin' || (x.type && !x.verrou && !x.attend); }, 9000, ou, 'la manche n’arrive pas');
  if (e.ecran === 'fin') return e;
  var consigne = await p.locator('#consigne').textContent();
  if (vues) vues[consigne] = 1;
  if (!consigne.trim()) souci(ou + ' : consigne vide');
  await inspecter(p, ou + ' « ' + consigne.slice(0, 30) + ' »');
  if (e.type === 'choix') {
    var nb = await p.locator('#scene .carte[data-v="' + e.bon + '"]').count();
    if (nb !== 1) souci(ou + ' : ' + nb + ' carte(s) portent la bonne réponse');
    if (fauter) {
      await toucher(p, '#scene .carte:not([data-v="' + e.bon + '"])', ou);
      await pause(600);   // la carte se secoue
      var aide = await p.locator('#aide').textContent();
      if (!(await p.locator('#aide').isVisible()) || aide.length < 12) souci(ou + ' : pas d’aide après une erreur');
      await inspecter(p, ou + ' (aide)');
      if ((await etat(p)).acquis !== e.acquis) souci(ou + ' : une erreur a fait gagner une étoile');
    }
    await toucher(p, '#scene .carte[data-v="' + e.bon + '"]', ou);
  } else if (e.type === 'calcul') {
    var taper = async function (n) { for (var ch of String(n)) await toucher(p, '.touche[data-t="' + ch + '"]', ou); await toucher(p, '.touche.ok', ou); };
    if (fauter) {
      await toucher(p, '.touche.ok', ou); if (!(await p.locator('#aide').isVisible())) souci(ou + ' : rien n’est dit quand on valide sans réponse');
      for (var x = 0; x < 2; x++) {
        await taper(e.bon + 1); await pause(600);
        if (!(await p.locator('#aide').isVisible())) souci(ou + ' : pas d’aide après une erreur');
        await inspecter(p, ou + ' (aide ' + (x + 1) + ')');
      }
      if ((await etat(p)).acquis !== e.acquis) souci(ou + ' : une erreur a fait gagner une étoile');
      await p.keyboard.type(String(e.bon) + '7'); await p.keyboard.press('Backspace'); await p.keyboard.press('Enter');   // et la réponse au clavier
    } else await taper(e.bon);
  } else if (e.type === 'tri') {
    if (fauter) {
      await toucher(p, '#scene .bac:not([data-v="' + e.bon + '"])', ou); await pause(600);   // le bac se secoue
      if (!(await p.locator('#aide').isVisible())) souci(ou + ' : pas d’aide après un mauvais bac');
      await inspecter(p, ou + ' (aide)');
      await glisserVers(p, '#scene .objet', '#scene .bac[data-v="' + e.bon + '"]');   // et la bonne réponse en glissant
    } else await toucher(p, '#scene .bac[data-v="' + e.bon + '"]', ou);
  } else if (e.type === 'ordre') {
    var suite = e.suite.slice();
    if (fauter) { var t = suite[0]; suite[0] = suite[1]; suite[1] = t; }
    for (var tour = 0; tour < 2; tour++) {
      for (var i = 0; i < suite.length; i++) { if (await p.locator('#scene .reserve .etape[data-v="' + suite[i] + '"]').count()) { await toucher(p, '#scene .reserve .etape[data-v="' + suite[i] + '"]', ou); await pause(40); } }
      if (e.age !== 4) await toucher(p, '#verifier', ou);
      if (!fauter || tour) break;
      await pause(e.age === 4 ? 900 : 300);
      if (!(await p.locator('#aide').isVisible())) souci(ou + ' : pas d’aide après un mauvais ordre');
      await inspecter(p, ou + ' (aide)');
      await attendre(p, function (x) { return !x.verrou; }, 4000, ou, 'les cartes fausses ne reviennent pas');
      await pause(100); suite = e.suite.slice();
    }
  }
  var f = await attendre(p, function (x) { return x.attend || x.ecran === 'fin'; }, 5000, ou, 'la bonne réponse n’est pas reconnue');
  if (f.attend) {
    var fait = await p.locator('#aide').textContent();
    if (fait.length < 12) souci(ou + ' : rien à retenir après la réussite');
    await pause(350);   // l'objet rangé finit de rejoindre sa place
    await inspecter(p, ou + ' (explication)');
    if (!fauter && f.acquis !== e.acquis + 1) souci(ou + ' : réussite du premier coup non comptée');
    if (fauter && f.acquis !== e.acquis) souci(ou + ' : étoile gagnée malgré l’erreur');
    // à 4 ans (et après un rangement réussi), le jeu passe tout seul à la suite : on ne touche « Continuer » que s'il est encore là
    if ((await etat(p)).attend) { var bs = await p.locator('#suite').boundingBox(); if (bs) await p.touchscreen.tap(bs.x + bs.width / 2, bs.y + bs.height / 2); }
  }
  return f;
}
async function mission(p, age, i, ou, capture, vues) {
  await toucher(p, '#missions .tuile[data-i="' + i + '"]', ou);
  var e, n = 0, pris = false;
  do {
    e = await manche(p, ou, n === 0, vues); n++;
    if (!pris && n === 2 && capture) { pris = true; await pause(400); await capture('jeu'); }
    if (n > 60) { souci(ou + ' : mission sans fin'); throw new Error('sans fin'); }
  } while (e.ecran !== 'fin');
  await pause(500); await inspecter(p, ou + ' (fin)');
  return n;
}
async function parcours(nav, w, h, age) {
  var ou0 = age + ' ans ' + w + '×' + h, p = await ouvrir(nav, { w: w, h: h }), vues = {};
  function cap(nom) { return dossier ? p.screenshot({ path: path.join(dossier, w + 'x' + h + '-' + age + '-' + nom + '.png') }) : Promise.resolve(); }
  try {
    await inspecter(p, ou0 + ' accueil'); if (age === 4) await cap('accueil');
    // la série difficile s'ouvre par « plus difficile », quand la série d'avant est finie
    if (age === 9) { await p.evaluate(function () { var f = {}; Missions[7].forEach(function (m) { f[m.id] = 1; }); localStorage.setItem('ferme-quatre-saisons-1', JSON.stringify({ son: true, faits: { 4: {}, 7: f } })); }); await p.reload(); await pause(200); }
    var entrer = async function () { await toucher(p, '.age[data-age="' + Math.min(age, 7) + '"]', ou0); await pause(200); if (age === 9) { await toucher(p, '#plusDifficile', ou0); await pause(200); } };
    await entrer(); await pause(100);
    if (await p.evaluate(function () { return document.body.dataset.serie; }) !== String(age)) souci(ou0 + ' : la série ouverte n’est pas la bonne');
    await inspecter(p, ou0 + ' carte'); await cap('carte');
    var nbm = await p.locator('#missions .tuile').count();
    for (var i = 0; i < nbm; i++) {
      var ou = ou0 + ' mission ' + (i + 1), ii = i;
      await mission(p, age, i, ou, function (n) { return cap('m' + (ii + 1) + '-' + n); }, vues);
      if (i === 0) await cap('fin');
      var lien = await p.locator('#paquet').isVisible();
      if (!lien) souci(ou + ' : pas de paquet de cartes offert');
      await toucher(p, '#versCarte', ou); await pause(250);
    }
    await cap('carte-finie');
    var mem = await p.evaluate(function () { return JSON.parse(localStorage.getItem('ferme-quatre-saisons-1')); });
    if (Object.keys(mem.faits[age]).length !== nbm) souci(ou0 + ' : sauvegarde incomplète');
    // rechargement : tout est gardé ; rejouer une mission ne redonne pas de paquet
    await p.reload(); await pause(200); await entrer();
    if (await p.locator('#missions .tuile.faite').count() !== nbm) souci(ou0 + ' : étoiles perdues au rechargement');
    await mission(p, age, 0, ou0 + ' (rejouée)');
    if (await p.locator('#paquet').isVisible()) souci(ou0 + ' : un second paquet pour la même mission');
  } catch (e) { if (!/bloqué|sans fin/.test(e.message)) souci(ou0 + ' : ' + e.message); if (dossier) await cap('ECHEC'); }
  await fermer(p, ou0);
  return Object.keys(vues).length;
}

/* ───────────── épreuves ───────────── */
async function epreuves(nav) {
  var p, e, ou;
  // 1. double toucher sur la bonne réponse : une seule étoile ; double toucher sur « Continuer » : une seule manche passée
  ou = 'double toucher'; p = await ouvrir(nav, {});
  await toucher(p, '.age[data-age="7"]', ou); await toucher(p, '.tuile[data-i="0"]', ou); await pause(300);
  e = await etat(p); var b = await p.locator('#scene .carte[data-v="' + e.bon + '"]').boundingBox();
  await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20);
  e = await etat(p); if (e.acquis !== 1) souci(ou + ' : ' + e.acquis + ' étoiles pour une réponse');
  b = await p.locator('#suite').boundingBox(); await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20); await pause(200);
  e = await etat(p); if (e.acquis !== 1 || e.attend) souci(ou + ' sur Continuer : état ' + JSON.stringify(e));
  // 2. deux doigts en même temps : la bonne et une mauvaise
  var c = await p.context().newCDPSession(p), bon = await p.locator('#scene .carte[data-v="' + e.bon + '"]').boundingBox(), faux = await p.locator('#scene .carte:not([data-v="' + e.bon + '"])').first().boundingBox();
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: bon.x + 30, y: bon.y + 30, id: 1 }, { x: faux.x + 30, y: faux.y + 30, id: 2 }] });
  await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(300);
  e = await etat(p); if (e.acquis > 2) souci('deux doigts : ' + e.acquis + ' étoiles');
  // 3. retour aux missions en pleine manche puis relance : pas de minuterie fantôme
  await toucher(p, '#maison', 'retour'); await pause(200); await toucher(p, '.tuile[data-i="0"]', 'retour'); await pause(2600);
  e = await etat(p); if (e.ecran !== 'jeu' || e.acquis !== 0 || e.verrou) souci('retour en cours de manche : état ' + JSON.stringify(e));
  // 4. son coupé : gardé après rechargement
  await toucher(p, '#son', 'son'); await p.reload(); await pause(200);
  if (await p.locator('#son').getAttribute('aria-pressed') !== 'true') souci('son coupé non gardé');
  await fermer(p, 'double toucher');
  // 5. sauvegardes abîmées
  var abimes = ['{', 'null', '[]', '42', '"x"', '{"faits":null}', '{"faits":{"4":7,"7":"x"}}', '{"faits":{"4":[1,2],"7":null},"son":"non"}', '{"faits":{"4":{"zzz":1}}}'];
  for (var k = 0; k < abimes.length; k++) {
    ou = 'sauvegarde abîmée ' + abimes[k];
    p = await ouvrir(nav, { avant: function (v) { try { if (!sessionStorage.getItem('pose')) { localStorage.setItem('ferme-quatre-saisons-1', v); sessionStorage.setItem('pose', '1'); } } catch (e) { /* rien */ } }, arg: abimes[k] });
    try {
      for (var age = 4; age <= 7; age += 3) {
        await toucher(p, '.age[data-age="' + age + '"]', ou); await pause(150);
        if (!(await p.locator('#missions .tuile:not([disabled])').count())) souci(ou + ' : aucune mission ouverte à ' + age + ' ans');
        if (age === 4) { await mission(p, 4, 0, ou); await toucher(p, '#versCarte', ou); await pause(150); }
        await toucher(p, '#maison', ou); await pause(150);
      }
    } catch (err) { souci(ou + ' : ' + err.message); }
    await fermer(p, ou);
  }
  // 6. stockage interdit, pas de voix, pas de son, pas de paquet de cartes, mouvement réduit : une mission entière quand même
  var cas = [
    ['stockage interdit', { avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } }],
    ['sans voix ni son', { avant: function () { delete window.speechSynthesis; try { Object.defineProperty(window, 'speechSynthesis', { value: undefined }); } catch (e) { /* rien */ } window.AudioContext = undefined; window.webkitAudioContext = undefined; } }],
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
      await toucher(p, '#encore', ou); await pause(300); e = await etat(p); if (e.ecran !== 'jeu') souci(ou + ' : mission suivante non lancée');
    } catch (err) { souci(ou + ' : ' + err.message); }
    await fermer(p, ou);
  }
  // 7. lien retour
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
  await reaction('carte', '.age[data-age="7"]'); await scene('carte');
  await reaction('jeu', '.tuile[data-i="0"]'); await scene('en jeu, au repos');
  var e = await etat(p);
  await reaction('aide (erreur)', '#scene .carte:not([data-v="' + e.bon + '"])'); await pause(900);
  await reaction('bravo (bonne réponse)', '#scene .carte[data-v="' + e.bon + '"]'); await scene('en jeu, explication', null, 2000);
  await toucher(p, '#suite', 'mesure');
  for (var k = 0; k < 40; k++) { e = await etat(p); if (e.acquis >= e.but - 1 && e.type && !e.attend && !e.verrou) break; await manche(p, 'mesure', false); }
  await pause(400); e = await etat(p);
  await toucher(p, '#scene .carte[data-v="' + e.bon + '"]', 'mesure'); await pause(300);
  var bs = await p.locator('#suite').boundingBox();
  await scene('fête', function () { return p.touchscreen.tap(bs.x + 20, bs.y + 20); }, 3500);
  await reaction('carte (depuis la fête)', '#versCarte');
  await fermer(p, 'mesure');
  process.stdout.write(JSON.stringify(R, null, 1) + '\n');
}

(async function () {
  var nav = await require('playwright').chromium.launch();
  if (args.indexOf('--mesure') >= 0) { await mesure(nav); await nav.close(); return; }
  if (dossier) fs.mkdirSync(dossier, { recursive: true });
  for (var t = 0; t < (args.indexOf('--sans-parcours') >= 0 ? 0 : TAILLES.length); t++) for (var ages = uneSerie ? [+uneSerie] : [4, 7, 9], ia = 0; ia < ages.length; ia++) {
    var age = ages[ia], n = await parcours(nav, TAILLES[t][0], TAILLES[t][1], age);
    console.log(age + ' ans, ' + TAILLES[t].join('×') + ' : ' + n + ' consignes différentes jouées');
  }
  if (args.indexOf('--sans-epreuves') < 0) await epreuves(nav);
  await nav.close();
  console.log(soucis.length ? soucis.length + ' anomalie(s)' : 'Tout est bon.');
  process.exit(soucis.length ? 1 : 0);
})();
