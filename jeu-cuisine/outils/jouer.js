// Joue réellement « Les petits chefs du monde » dans Chromium (Playwright), au toucher : toutes les missions des deux âges,
// à cinq tailles d'écran, avec une erreur volontaire au début de chaque mission (pour lire l'aide), puis des épreuves
// (double toucher, deux doigts, sauvegarde abîmée, stockage interdit, pas de voix, pas de paquet de cartes, rechargement,
// mouvement réduit, son coupé). Sort avec le code 1 à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   node jeu-cuisine/outils/jouer.js [dossier des captures]      options : --vite (une taille)  --taille=390x844  --age=7  --sans-epreuves  --sans-parcours
// node jeu-cuisine/outils/jouer.js --mesure   : fluidité, processeur ralenti 4 fois (JSON sur la sortie standard)
'use strict';
var fs = require('fs'), path = require('path');
var URL_JEU = process.env.JEU_URL || 'http://localhost:8811/jeu-cuisine/';
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var args = process.argv.slice(2), dossier = args.filter(function (a) { return a[0] !== '-'; })[0] || '';
var unAge = +(args.filter(function (a) { return /^--age=/.test(a); })[0] || '').slice(6);
var uneTaille = (args.filter(function (a) { return /^--taille=/.test(a); })[0] || '').slice(9);
if (uneTaille) TAILLES = [uneTaille.split('x').map(Number)]; else if (args.indexOf('--vite') >= 0) TAILLES = [TAILLES[0]];
var soucis = [];
function souci(t) { if (soucis.indexOf(t) < 0) { soucis.push(t); console.error('  !! ' + t); } }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

async function ouvrir(nav, o) {
  o = o || {};
  var ctx = await nav.newContext({ viewport: { width: o.w || 1180, height: o.h || 820 }, deviceScaleFactor: 1, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var p = await ctx.newPage(); p.erreurs = []; p.nom = (o.w || 1180) + 'x' + (o.h || 820);
  p.on('pageerror', function (e) { p.erreurs.push('exception : ' + e.message); });
  p.on('console', function (m) { if (m.type() === 'error' && !/Failed to load resource|net::ERR/i.test(m.text())) p.erreurs.push('console : ' + m.text()); });
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  if (o.sansPaquet) await ctx.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  if (o.avant) await p.addInitScript(o.avant, o.arg);
  await p.goto(URL_JEU, { waitUntil: 'load' }); await pause(150);
  return p;
}
async function fermer(p, ou) { p.erreurs.forEach(function (e) { souci(ou + ' : ' + e); }); await p.context().close(); }
function etat(p) { return p.evaluate(function () { return window.Chefs.etat(); }); }

// ce qu'un œil verrait : débordement, bouton hors écran ou trop petit, texte coupé
async function inspecter(p, ou) {
  var l = await p.evaluate(function () {
    var r = [], W = innerWidth, H = innerHeight, de = document.documentElement;
    if (de.scrollWidth > W + 1) r.push('la page déborde en largeur (' + de.scrollWidth + ' > ' + W + ')');
    if (de.scrollHeight > H + 1) r.push('la page déborde en hauteur (' + de.scrollHeight + ' > ' + H + ')');
    function vu(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && +s.opacity > 0.05; }
    Array.prototype.forEach.call(document.querySelectorAll('button, a'), function (e) {
      if (!vu(e) || e.closest('[hidden]') || e.classList.contains('range')) return;   // un jeton rangé n'est plus une cible
      var b = e.getBoundingClientRect(), nom = e.id ? '#' + e.id : '.' + String(e.className).split(' ')[0];
      if (b.left < -4 || b.top < -4 || b.right > W + 4 || b.bottom > H + 4) r.push(nom + ' sort de l’écran (' + [b.left, b.top, b.right, b.bottom].map(Math.round) + ')');
      // huit cases côte à côte sur un téléphone : 39 × 48 px au moins
      if (Math.round(Math.min(b.width, b.height)) < 44 && !(e.classList.contains('case') && b.width > 38 && b.height >= 47)) r.push(nom + ' : cible de ' + Math.round(b.width) + ' × ' + Math.round(b.height) + ' px');
    });
    Array.prototype.forEach.call(document.querySelectorAll('main p, main b, main span, main h1, main h2, main i, main h3, main li, #bravo p, #bravo h2, #bravo a, #bravo button'), function (e) {
      if (!vu(e) || e.closest('[hidden]') || !e.textContent.trim()) return;
      var s = getComputedStyle(e), b = e.getBoundingClientRect();
      if ((s.overflowX !== 'visible' || s.overflowY !== 'visible') && (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + 2)) r.push('texte coupé : « ' + e.textContent.trim().slice(0, 40) + ' »');
      if (b.width && (b.right > W + 1 || b.left < -1 || b.bottom > H + 1)) r.push('texte hors écran : « ' + e.textContent.trim().slice(0, 40) + ' »');
      // un texte qui dépasse de sa carte
      var c = e.closest('button, #bandeau, .bac, .fiche-q, .carton');
      if (c && c !== e && !e.classList.contains('nom')) { var cb = c.getBoundingClientRect(); if (b.right > cb.right + 2 || b.left < cb.left - 2 || b.bottom > cb.bottom + 3 || b.top < cb.top - 3) r.push('texte qui dépasse de sa carte : « ' + e.textContent.trim().slice(0, 40) + ' »'); }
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

// une manche : une erreur volontaire si demandé (pour lire l'aide), puis tout ce qu'il faut pour la gagner, puis « Suivant »
async function tour(p, ou, fauter, vues) {
  var e = await attendre(p, function (x) { return x.bravo || (x.ecran === 'jeu' && x.k && !x.suite); }, 9000, ou, 'la manche n’arrive pas');
  if (e.bravo) return e;
  var k = e.k, ki = e.ki, i;
  ou += ' [' + k.type + ' ' + (k.bon !== undefined && k.type === 'trouve' ? k.bon : k.titre || '') + ']';
  if (vues) vues[k.type + (k.type === 'trouve' ? k.bon : k.titre || k.q || k.consigne || 'carte')] = 1;
  if (!(await p.locator('#consigne').evaluate(e => e.textContent)).trim()) souci(ou + ' : consigne vide');
  await pause(450); await inspecter(p, ou);
  if (dossier && !tour['vu' + p.nom + e.age + e.mi + k.type]) { tour['vu' + p.nom + e.age + e.mi + k.type] = 1; await p.screenshot({ path: path.join(dossier, p.nom + '-' + e.age + '-m' + String(e.mi + 1).padStart(2, '0') + '-' + k.type + '.png') }); }
  async function aideLue(quoi) {
    await pause(450); var a = p.locator('#aide'), t = await a.isVisible() ? await a.textContent() : '';
    if (t.length < 15 || (await a.getAttribute('class')) === 'ok') souci(ou + ' : pas d’aide qui explique après ' + quoi + ' (« ' + t + ' »)');
    await inspecter(p, ou + ' (aide)');
  }
  if (k.type === 'trouve') {
    if (fauter) { await toucher(p, '.image:not([data-id="' + k.bon + '"])', ou); await aideLue('une erreur'); }
    await toucher(p, '.image[data-id="' + k.bon + '"]', ou);
  } else if (k.type === 'tri') {
    for (i = 0; i < k.items.length; i++) {
      var j = '#plateau .jeton[data-i="' + i + '"]', it = k.items[i];
      if (fauter && !i) { await toucher(p, j, ou); await toucher(p, '.bac:not([data-bac="' + it.bac + '"])', ou); await aideLue('un mauvais bac'); }
      if (i === 1) await glisserVers(p, j, '.bac[data-bac="' + it.bac + '"]');
      else { await toucher(p, j, ou); await toucher(p, '.bac[data-bac="' + it.bac + '"]', ou); }
      await pause(120);
      if (await p.locator(j).count()) souci(ou + ' : « ' + (it.id || it.txt) + ' » n’est pas rangé');
      if (i === k.items.length - 2) { await pause(450); await inspecter(p, ou + ' (bacs presque pleins)'); if (dossier) await p.screenshot({ path: path.join(dossier, p.nom + '-' + e.age + '-m' + String(e.mi + 1).padStart(2, '0') + '-tri-plein.png') }); }
    }
  } else if (k.type === 'ordre') {
    if (fauter) { await toucher(p, '#cartes .etape-carte[data-i="1"]', ou); await aideLue('une mauvaise étape'); }
    for (i = 0; i < k.etapes.length; i++) { await toucher(p, '#cartes .etape-carte[data-i="' + i + '"]', ou); await pause(120); }
  } else if (k.type === 'carte') {
    for (i = 0; i < k.plats.length; i++) {
      var pays = await p.evaluate(function (id) { return window.Donnees.PLATS[id].pays; }, k.plats[i]);
      if (fauter && !i) { await toucher(p, '.pin:not([data-pays="' + pays + '"])', ou); await aideLue('un mauvais pays'); }
      await toucher(p, '.pin[data-pays="' + pays + '"]', ou); await attendre(p, function (x) { return x.suite; }, 3000, ou, 'le bon pays n’est pas reconnu');
      await pause(350); if (i < 2 || i === k.plats.length - 1) await inspecter(p, ou + ' (pays trouvé)');
      if (i < k.plats.length - 1) { await toucher(p, '#suite', ou); await pause(150); }
    }
  } else if (k.type === 'quantites') {
    var f = k.vers / k.de;
    if (fauter) { await toucher(p, '#valider', ou); await aideLue('de mauvaises quantités'); }
    for (i = 0; i < k.lignes.length; i++) { var l = k.lignes[i], pas = Math.round((l.q * f - l.q) / l.pas), li = '.ligne[data-i="' + i + '"] '; for (var n = 0; n < Math.abs(pas); n++) await toucher(p, li + (pas > 0 ? '.plus' : '.moins'), ou); }
    await toucher(p, '#valider', ou);
  } else if (k.type === 'mesurer') {
    if (fauter) { await toucher(p, '.piece:last-child', ou); await toucher(p, '#valider', ou); await aideLue('une mauvaise mesure'); await toucher(p, '.pose', ou); }
    for (var reste = k.but, ip = 0; ip < k.pieces.length; ip++) while (reste >= k.pieces[ip]) { reste -= k.pieces[ip]; await toucher(p, '.piece[data-v="' + k.pieces[ip] + '"]', ou); await pause(40); }
    await pause(500); await inspecter(p, ou + ' (mesure prête)'); if (dossier) await p.screenshot({ path: path.join(dossier, p.nom + '-' + e.age + '-m' + String(e.mi + 1).padStart(2, '0') + '-mesure-prete.png') });
    await toucher(p, '#valider', ou);
  } else if (k.type === 'qcm') {
    if (fauter) { await toucher(p, '.reponse:not([data-i="' + k.bon + '"])', ou); await aideLue('une erreur'); }
    await toucher(p, '.reponse[data-i="' + k.bon + '"]', ou);
  }
  e = await attendre(p, function (x) { return x.suite || x.bravo || x.ki !== ki; }, 9000, ou, 'la manche gagnée n’est pas reconnue');
  if (e.suite) { await pause(350); await inspecter(p, ou + ' (explication)'); if ((await p.locator('#aide').evaluate(e => e.textContent)).length < 15) souci(ou + ' : rien à retenir'); await toucher(p, '#suite', ou); await pause(120); }
  return etat(p);
}
async function mission(p, age, i, ou, capture, vues) {
  await toucher(p, '#etapes li:nth-child(' + (i + 1) + ') .etape', ou);
  var e, n = 0;
  do {
    
    e = await tour(p, ou, n === 0, vues); n++;
    if (n > 30) { souci(ou + ' : mission sans fin'); throw new Error('sans fin'); }
  } while (!e.bravo);
  await pause(500); await inspecter(p, ou + ' (bravo)');
  return n;
}
var SEPT = require('../donnees.js').MISSIONS[7].map(function (m) { return m.id; });
async function parcours(nav, w, h, age) {
  var ou0 = age + ' ans ' + w + '×' + h, p = await ouvrir(nav, { w: w, h: h, avant: age === 9 ? function (l) { if (!localStorage.getItem('petits-chefs')) localStorage.setItem('petits-chefs', JSON.stringify({ faits: { 7: l } })); } : null, arg: SEPT }), vues = {};
  // la troisième série s'ouvre quand la deuxième est finie : par « Plus difficile »
  async function porte() { await toucher(p, '.age[data-age="' + (age === 9 ? 7 : age) + '"]', ou0); await pause(300); if (age === 9) { await inspecter(p, ou0 + ' série 7 finie'); await cap('carnet7'); await toucher(p, '#plusDifficile', ou0); await pause(250); } }
  function cap(nom) { return dossier ? p.screenshot({ path: path.join(dossier, w + 'x' + h + '-' + age + '-' + nom + '.png') }) : Promise.resolve(); }
  try {
    await inspecter(p, ou0 + ' accueil'); if (age === 4) await cap('accueil');
    await porte();
    await inspecter(p, ou0 + ' missions'); await cap('carte');
    var nbm = await p.locator('#etapes .etape').count();
    for (var i = 0; i < nbm; i++) {
      var ou = ou0 + ' mission ' + (i + 1), ii = i;
      await mission(p, age, i, ou, function (n) { return cap('m' + (ii + 1) + '-' + n); }, vues);
      if (i === 0 || i === nbm - 1) await cap('bravo' + (i + 1));
      if (!(await p.locator('#paquet').isVisible())) souci(ou + ' : pas de paquet de cartes offert');
      await toucher(p, '#versCarnet', ou); await pause(250);
    }
    await cap('carte-finie');
    var mem = await p.evaluate(function () { return JSON.parse(localStorage.getItem('petits-chefs')); });
    if (mem.faits[age].length !== nbm) souci(ou0 + ' : sauvegarde incomplète');
    await p.reload(); await pause(200); await porte();
    if (await p.locator('#etapes .etape.faite').count() !== nbm) souci(ou0 + ' : étoiles perdues au rechargement');
    await mission(p, age, 0, ou0 + ' (rejouée)');
    if (await p.locator('#paquet').isVisible()) souci(ou0 + ' : un second paquet pour la même mission');
  } catch (e) { if (!/bloqué|sans fin/.test(e.message)) souci(ou0 + ' : ' + e.message); if (dossier) await cap('ECHEC'); }
  await fermer(p, ou0);
  return Object.keys(vues).length;
}

/* ───────────── épreuves ───────────── */
async function epreuves(nav) {
  var p, e, ou, b;
  // 1. double toucher sur la bonne réponse : une seule manche passée, une seule étoile ; la fête reste ouverte
  ou = 'double toucher'; p = await ouvrir(nav, {});
  await toucher(p, '.age[data-age="4"]', ou); await pause(200); await toucher(p, '#etapes li:nth-child(1) .etape', ou); await pause(300);
  for (var k = 0; k < 5; k++) {
    e = await etat(p); b = await p.locator('.image[data-id="' + e.k.bon + '"]').boundingBox(); await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20);
    e = await attendre(p, function (x) { return x.bravo || x.ki !== k; }, 9000, ou, 'manche bloquée'); if (k < 4 && (e.ki !== k + 1 || e.pas !== k + 1)) souci(ou + ' : après la manche ' + (k + 1) + ', ' + JSON.stringify([e.ki, e.pas]));
    await pause(80);
  }
  if (!e.bravo) souci(ou + ' : pas de fête');
  await toucher(p, '#versCarnet', ou); await pause(200);
  // 2. deux doigts en même temps : la bonne et une mauvaise réponse ; puis deux jetons glissés à la fois dans un tri
  await toucher(p, '#etapes li:nth-child(1) .etape', ou); await pause(300); e = await etat(p);
  var c = await p.context().newCDPSession(p), bon = await p.locator('.image[data-id="' + e.k.bon + '"]').boundingBox(), faux = await p.locator('.image:not([data-id="' + e.k.bon + '"])').first().boundingBox();
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: faux.x + 30, y: faux.y + 30, id: 1 }, { x: bon.x + 30, y: bon.y + 30, id: 2 }] });
  await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(300);
  e = await etat(p); if (e.ki !== 0 || e.ecran !== 'jeu') souci('deux doigts : ' + JSON.stringify([e.ki, e.ecran]));
  await p.evaluate(function () { localStorage.setItem('petits-chefs', JSON.stringify({ faits: { 4: ['fruits', 'potager'], 7: [] } })); }); await p.reload(); await pause(200);
  await toucher(p, '.age[data-age="4"]', ou); await pause(200); await toucher(p, '#etapes li:nth-child(3) .etape', ou); await pause(400);
  var j1 = await p.locator('.jeton').nth(0).boundingBox(), j2 = await p.locator('.jeton').nth(1).boundingBox(), pas;
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: j1.x + 30, y: j1.y + 30, id: 1 }, { x: j2.x + 30, y: j2.y + 30, id: 2 }] });
  for (pas = 1; pas <= 5; pas++) await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: j1.x + 30, y: j1.y + 30 + 25 * pas, id: 1 }, { x: j2.x + 30, y: j2.y + 30 + 25 * pas, id: 2 }] });
  await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(500);
  var perdus = await p.evaluate(function () { return Array.prototype.filter.call(document.querySelectorAll('#plateau .jeton'), function (x) { return x.classList.contains('porte') || x.style.transform || x.style.visibility; }).length; });
  if (perdus) souci('deux jetons glissés à la fois : ' + perdus + ' jeton(s) restent en l’air');
  // 3. retour au carnet en pleine manche, puis relance : on repart du début
  await toucher(p, '#chef', 'retour'); await pause(300);   // Chromium simulé perd le premier toucher qui suit un geste à deux doigts
  await toucher(p, '#maison', 'retour'); await pause(200); await toucher(p, '#etapes li:nth-child(1) .etape', 'retour'); await pause(1200);
  e = await etat(p); if (e.ecran !== 'jeu' || e.ki !== 0) souci('retour en cours de manche : ' + JSON.stringify([e.ecran, e.ki]));
  // 4. son coupé : gardé après rechargement
  await toucher(p, '#son', 'son'); await p.reload(); await pause(200);
  if (await p.locator('#son').getAttribute('aria-pressed') !== 'true') souci('son coupé non gardé');
  await fermer(p, 'double toucher');
  // 6. sauvegardes abîmées
  var abimes = ['{', 'null', '[]', '42', '"x"', '{"faits":null}', '{"faits":{"4":7,"7":"x"}}', '{"faits":{"4":[1,null,{}],"7":["zzz"]},"son":"non"}', '{"faits":{"4":["fruits"]}}'];
  for (k = 0; k < abimes.length; k++) {
    ou = 'sauvegarde abîmée ' + abimes[k];
    p = await ouvrir(nav, { avant: function (v) { try { if (!sessionStorage.getItem('pose')) { localStorage.setItem('petits-chefs', v); sessionStorage.setItem('pose', '1'); } } catch (e) { /* rien */ } }, arg: abimes[k] });
    try {
      for (var age = 4; age <= 7; age += 3) {
        await toucher(p, '.age[data-age="' + age + '"]', ou); await pause(150);
        if (!(await p.locator('#etapes .etape:not(.fermee)').count())) souci(ou + ' : aucune mission ouverte à ' + age + ' ans');
        if (age === 7) { await mission(p, 7, 0, ou); await toucher(p, '#versCarnet', ou); await pause(150); }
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
      await toucher(p, '#suivante', ou); await pause(300); e = await etat(p); if (e.ecran !== 'jeu') souci(ou + ' : mission suivante non lancée');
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
  await reaction('carnet', '.age[data-age="4"]'); await scene('carnet');
  await reaction('jeu', '#etapes li:nth-child(1) .etape'); await scene('en jeu, au repos');
  var e = await etat(p);
  await reaction('aide (erreur)', '.image:not([data-id="' + e.k.bon + '"])'); await scene('en jeu, aide affichée', null, 2000);
  await reaction('bravo (bonne réponse)', '.image[data-id="' + e.k.bon + '"]'); await pause(300);
  for (var k = 1; k < 5; k++) { e = await attendre(p, function (x) { return x.ki === k; }, 9000, 'mesure', 'manche'); await pause(300); if (k < 4) await toucher(p, '.image[data-id="' + e.k.bon + '"]', 'mesure'); }
  var bs = await p.locator('.image[data-id="' + e.k.bon + '"]').boundingBox();
  await p.touchscreen.tap(bs.x + 20, bs.y + 20); await attendre(p, function (x) { return x.bravo; }, 9000, 'mesure', 'fête');
  await scene('fête', null, 3500);
  await reaction('carnet (depuis la fête)', '#versCarnet');
  // la mappemonde, à 7 ans
  await toucher(p, '#maison', 'mesure'); await pause(300); await toucher(p, '.age[data-age="7"]', 'mesure'); await reaction('mappemonde', '#etapes li:nth-child(1) .etape'); await scene('mappemonde, au repos');
  await fermer(p, 'mesure');
  process.stdout.write(JSON.stringify(R, null, 1) + '\n');
}

(async function () {
  var nav = await require('playwright').chromium.launch();
  if (args.indexOf('--mesure') >= 0) { await mesure(nav); await nav.close(); return; }
  if (dossier) fs.mkdirSync(dossier, { recursive: true });
  for (var t = 0; t < (args.indexOf('--sans-parcours') >= 0 ? 0 : TAILLES.length); t++) for (var ia = 0; ia < 3; ia++) { var age = [4, 7, 9][ia];
    if (unAge && age !== unAge) continue;
    var n = await parcours(nav, TAILLES[t][0], TAILLES[t][1], age);
    console.log(age + ' ans, ' + TAILLES[t].join('×') + ' : ' + n + ' défis différents joués');
  }
  if (args.indexOf('--sans-epreuves') < 0) await epreuves(nav);
  await nav.close();
  console.log(soucis.length ? soucis.length + ' anomalie(s)' : 'Tout est bon.');
  process.exit(soucis.length ? 1 : 0);
})();
