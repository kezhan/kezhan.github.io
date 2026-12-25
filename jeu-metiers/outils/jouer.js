// Joue réellement « La ville des métiers » dans Chromium (Playwright), au toucher : toutes les missions des deux âges,
// à cinq tailles d'écran, avec une erreur volontaire au début de chaque mission (pour lire l'aide), puis des épreuves
// (double toucher, deux doigts, sauvegarde abîmée, stockage interdit, pas de voix, pas de paquet de cartes, rechargement,
// mouvement réduit, son coupé). Sort avec le code 1 à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   node jeu-metiers/outils/jouer.js [dossier des captures]      options : --vite (une taille)  --taille=390x844  --sans-epreuves  --sans-parcours
// node jeu-metiers/outils/jouer.js --mesure   : fluidité, processeur ralenti 4 fois (JSON sur la sortie standard)
'use strict';
var fs = require('fs'), path = require('path');
var URL_JEU = process.env.JEU_URL || 'http://localhost:8811/jeu-metiers/';
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var args = process.argv.slice(2), dossier = args.filter(function (a) { return a[0] !== '-'; })[0] || '';
var uneTaille = (args.filter(function (a) { return /^--taille=/.test(a); })[0] || '').slice(9);
if (uneTaille) TAILLES = [uneTaille.split('x').map(Number)]; else if (args.indexOf('--vite') >= 0) TAILLES = [TAILLES[0]];
var AGES = (args.filter(function (a) { return /^--age=/.test(a); })[0] || '--age=4,7,9').slice(6).split(',').map(Number);   // --age=9 : la troisième série seulement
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
function etat(p) { return p.evaluate(function () { return window.Metiers.etat(); }); }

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
      if (Math.round(Math.min(b.width, b.height)) < 44 && !e.classList.contains('pale')) r.push(nom + ' : cible de ' + Math.round(b.width) + ' × ' + Math.round(b.height) + ' px');
    });
    Array.prototype.forEach.call(document.querySelectorAll('main p, main b, main span, main h1, main h2, main output, #bravo p, #bravo h2, #bravo a, #bravo button'), function (e) {
      if (!vu(e) || e.closest('[hidden]') || !e.textContent.trim()) return;
      var s = getComputedStyle(e), b = e.getBoundingClientRect();
      if ((s.overflowX !== 'visible' || s.overflowY !== 'visible') && (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + 2)) r.push('texte coupé : « ' + e.textContent.trim().slice(0, 40) + ' »');
      if (b.width && (b.right > W + 1 || b.left < -1 || b.bottom > H + 1)) r.push('texte hors écran : « ' + e.textContent.trim().slice(0, 40) + ' »');
      // un texte qui dépasse de sa carte
      var c = e.closest('button, #pied, .carton');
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

// un tour : une erreur volontaire si demandé (pour lire l'aide), puis la bonne réponse ; rend l'état après « Continuer »
async function tour(p, ou, fauter, vues) {
  var e = await attendre(p, function (x) { return x.ecran === 'bravo' || (x.ecran === 'jeu' && x.type && !x.fini); }, 9000, ou, 'le tour n’arrive pas');
  if (e.ecran === 'bravo') return e;
  var consigne = await p.locator('#consigne').textContent();
  if (vues) vues[consigne] = 1;
  if (!consigne.trim()) souci(ou + ' : consigne vide');
  await pause(350); await inspecter(p, ou + ' « ' + consigne.slice(0, 30) + ' »');
  async function aideLue(quoi) {
    await pause(500);
    var a = await p.locator('#aide').textContent(), cl = await p.locator('#aide').getAttribute('class');
    if (cl !== 'non' || a.length < 15) souci(ou + ' : pas d’aide qui explique après ' + quoi + ' (« ' + a + ' »)');
    await inspecter(p, ou + ' (aide)');
  }
  if (e.type === 'choix') {
    if (await p.locator('#reponses .option[data-bon]').count() !== 1) souci(ou + ' : il faut une bonne réponse, une seule');
    if (fauter) { await toucher(p, '#reponses .option:not([data-bon])', ou); await aideLue('une erreur'); if ((await etat(p)).fini) souci(ou + ' : une erreur termine le tour'); }
    await toucher(p, '#reponses .option[data-bon]', ou);
  } else if (e.type === 'habiller') {
    if (fauter) { await toucher(p, '#reponses .option:not([data-bon])', ou); await aideLue('un mauvais habit'); }
    var nb = await p.locator('#reponses .option[data-bon]').count();
    for (var i = 0; i < nb; i++) { await toucher(p, '#reponses .option[data-bon]:not(:disabled)', ou); await pause(120); }
  } else if (e.type === 'ordre') {
    var n = await p.locator('#reponses .rail .place').count(), suite = [], k;
    for (k = 0; k < n; k++) suite.push(k);
    if (fauter) { suite[0] = 1; suite[1] = 0; }
    for (var essai = 0; essai < 2; essai++) {
      for (k = 0; k < suite.length; k++) { if (await p.locator('#reponses .tas .carte[data-carte="' + suite[k] + '"]').count()) { await toucher(p, '#reponses .tas .carte[data-carte="' + suite[k] + '"]', ou); await pause(60); } }
      if (e.age !== 4) { await pause(100); await inspecter(p, ou + ' (cartes posées)'); await toucher(p, '#verifier', ou); } else await pause(1100);
      if (!fauter || essai) break;
      await aideLue('un mauvais ordre'); suite = suite.slice().sort();
    }
  } else if (e.type === 'tri') {
    for (var q = 0; q < 12 && !(await etat(p)).fini; q++) {
      var bon = await p.locator('#reponses').getAttribute('data-bon');
      if (!q && fauter) { await toucher(p, '.bac:not([data-bac="' + bon + '"])', ou); await aideLue('un mauvais bac'); }
      await toucher(p, '.bac[data-bac="' + bon + '"]', ou); await pause(150); if (q < 9) await inspecter(p, ou + ' (carte rangée)');
    }
  } else if (e.type === 'calcul') {
    async function taper(nombre) { var c = String(nombre); for (var j = 0; j < c.length; j++) await toucher(p, '.touche[data-touche="' + c[j] + '"]', ou); await toucher(p, '.touche.ok', ou); }
    if (fauter) { await taper(e.rep + 1); await aideLue('un mauvais calcul'); await taper(e.rep + 2); await pause(300); await taper(e.rep + 3); await aideLue('trois mauvais calculs'); }
    await taper(e.rep);
  }
  var f = await attendre(p, function (x) { return x.fini; }, 5000, ou, 'la bonne réponse n’est pas reconnue');
  var bravo = await p.locator('#aide').textContent();
  if (bravo.length < 15 || (await p.locator('#aide').getAttribute('class')) !== 'oui') souci(ou + ' : rien à retenir après la réussite (« ' + bravo + ' »)');
  await pause(300); await inspecter(p, ou + ' (explication)');
  await toucher(p, '#suivant', ou); await pause(120);
  return etat(p);
}
async function mission(p, age, i, ou, capture, vues) {
  await toucher(p, '#missions .pin:nth-child(' + (i + 1) + ')', ou);
  var e, n = 0;
  do {
    if (capture && (n === 1 || args.indexOf('--tout') >= 0)) { await pause(500); await capture('jeu' + (n === 1 ? '' : n)); }
    e = await tour(p, ou, n === 0, vues); n++;
    if (n > 30) { souci(ou + ' : mission sans fin'); throw new Error('sans fin'); }
  } while (e.ecran !== 'bravo');
  await pause(500); await inspecter(p, ou + ' (bravo)');
  return n;
}
async function parcours(nav, w, h, age) {
  var ou0 = age + ' ans ' + w + '×' + h, vues = {}, porte = age === 4 ? 4 : 7;
  // la troisième série s'ouvre quand la deuxième est finie
  var p = await ouvrir(nav, { w: w, h: h, avant: age === 9 ? function () { if (!localStorage.getItem('metiers-progres')) localStorage.setItem('metiers-progres', JSON.stringify({ son: true, 4: { faits: [] }, 7: { faits: ['mots1', 'pain', 'calcul1', 'lettre', 'depend1', 'mots2', 'maison', 'calcul2', 'depend2', 'defi7'] } })); } : null });
  async function porter() { await toucher(p, '.age[data-age="' + porte + '"]', ou0); await pause(300); if (age === 9) { await inspecter(p, ou0 + ' série 7 finie'); await toucher(p, '#plusDifficile', ou0); await pause(300); } }
  function cap(nom) { return dossier ? p.screenshot({ path: path.join(dossier, w + 'x' + h + '-' + age + '-' + nom + '.png') }) : Promise.resolve(); }
  try {
    await inspecter(p, ou0 + ' accueil'); if (age === 4) await cap('accueil');
    await porter();
    await inspecter(p, ou0 + ' ville'); await cap('ville');
    var nbm = await p.locator('#missions .pin').count();
    for (var i = 0; i < nbm; i++) {
      var ou = ou0 + ' mission ' + (i + 1), ii = i;
      await mission(p, age, i, ou, function (n) { return cap('m' + (ii + 1) + '-' + n); }, vues);
      if (i === 0 || i === nbm - 1) await cap('bravo' + (i + 1));
      if (!(await p.locator('#paquet').isVisible())) souci(ou + ' : pas de paquet de cartes offert');
      await toucher(p, '#versVille', ou); await pause(250);
    }
    await cap('ville-finie');
    var mem = await p.evaluate(function () { return JSON.parse(localStorage.getItem('metiers-progres')); });
    if (mem[age].faits.length !== nbm) souci(ou0 + ' : sauvegarde incomplète');
    await p.reload(); await pause(200); await porter();
    if (await p.locator('#missions .pin.fait').count() !== nbm) souci(ou0 + ' : étoiles perdues au rechargement');
    await mission(p, age, 0, ou0 + ' (rejouée)');
    if (await p.locator('#paquet').isVisible()) souci(ou0 + ' : un second paquet pour la même mission');
  } catch (e) { if (!/bloqué|sans fin/.test(e.message)) souci(ou0 + ' : ' + e.message); if (dossier) await cap('ECHEC'); }
  await fermer(p, ou0);
  return Object.keys(vues).length;
}

/* ───────────── épreuves ───────────── */
async function epreuves(nav) {
  var p, e, ou, b;
  // 1. double toucher sur la bonne réponse, puis sur « Continuer » : un seul tour passé ; au dernier tour, la fête ne se referme pas toute seule
  ou = 'double toucher'; p = await ouvrir(nav, {});
  await toucher(p, '.age[data-age="4"]', ou); await pause(200); await toucher(p, '#missions .pin:nth-child(1)', ou); await pause(300);
  for (var k = 0; k < 4; k++) {
    b = await p.locator('#reponses .option[data-bon]').boundingBox(); await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20); await pause(150);
    b = await p.locator('#suivant').boundingBox(); await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20); await pause(250);
    e = await etat(p);
    if (k < 3 && (e.tour !== k + 1 || e.ecran !== 'jeu')) souci(ou + ' : après le tour ' + (k + 1) + ', état ' + JSON.stringify(e));
  }
  if (e.ecran !== 'bravo') souci(ou + ' sur le dernier « Continuer » : la fête a disparu (' + JSON.stringify(e) + ')');
  await toucher(p, '#versVille', ou); await pause(200);
  // 2. deux doigts en même temps : la bonne et une mauvaise réponse
  await toucher(p, '#missions .pin:nth-child(2)', ou); await pause(300);
  var c = await p.context().newCDPSession(p), bon = await p.locator('#reponses .option[data-bon]').boundingBox(), faux = await p.locator('#reponses .option:not([data-bon])').first().boundingBox();
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: faux.x + 30, y: faux.y + 30, id: 1 }, { x: bon.x + 30, y: bon.y + 30, id: 2 }] });
  await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(300);
  e = await etat(p); if (e.tour !== 0 || e.ecran !== 'jeu') souci('deux doigts : état ' + JSON.stringify(e));
  // 3. retour à la ville en plein tour, puis relance : on repart du début, sans minuterie fantôme
  await toucher(p, '#maison', 'retour'); await pause(200); await toucher(p, '#missions .pin:nth-child(8)', 'retour'); await pause(1500);
  e = await etat(p); if (e.ecran !== 'jeu' || e.tour !== 0 || e.fini) souci('retour en cours de tour : état ' + JSON.stringify(e));
  // 4. son coupé : gardé après rechargement
  await toucher(p, '#son', 'son'); await p.reload(); await pause(200);
  if (await p.locator('#son').getAttribute('aria-pressed') !== 'true') souci('son coupé non gardé');
  // 5. à 7 ans, une mission fermée explique pourquoi
  await toucher(p, '.age[data-age="7"]', 'cadenas'); await pause(200); await toucher(p, '#missions .pin:nth-child(3)', 'cadenas'); await pause(200);
  if (!(await p.locator('#mot').isVisible())) souci('mission fermée : aucune explication'); else await inspecter(p, 'mission fermée');
  await fermer(p, 'double toucher');
  // 6. sauvegardes abîmées
  var abimes = ['{', 'null', '[]', '42', '"x"', '{"4":null,"7":null}', '{"4":{"faits":7},"7":{"faits":"x"}}', '{"4":{"faits":[1,null,{}]},"7":{"faits":["zzz"]},"son":"non"}', '{"4":{"faits":["outils1"]}}'];
  for (k = 0; k < abimes.length; k++) {
    ou = 'sauvegarde abîmée ' + abimes[k];
    p = await ouvrir(nav, { avant: function (v) { try { if (!sessionStorage.getItem('pose')) { localStorage.setItem('metiers-progres', v); sessionStorage.setItem('pose', '1'); } } catch (e) { /* rien */ } }, arg: abimes[k] });
    try {
      for (var age = 4; age <= 7; age += 3) {
        await toucher(p, '.age[data-age="' + age + '"]', ou); await pause(150);
        if (!(await p.locator('#missions .pin:not(.ferme)').count())) souci(ou + ' : aucune mission ouverte à ' + age + ' ans');
        if (age === 7) { await mission(p, 7, 0, ou); await toucher(p, '#versVille', ou); await pause(150); }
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
      await toucher(p, '.age[data-age="4"]', ou); await pause(200); await mission(p, 4, 3, ou);
      if (ou === 'sans paquet.js' && await p.locator('#paquet').isVisible()) souci(ou + ' : lien vers un paquet qui n’existe pas');
      if (ou === 'mouvement réduit') { var anim = await p.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).length; }); if (anim) souci(ou + ' : ' + anim + ' animation(s) tournent encore'); }
      await toucher(p, '#encore', ou); await pause(300); e = await etat(p); if (e.ecran !== 'jeu') souci(ou + ' : mission suivante non lancée');
    } catch (err) { souci(ou + ' : ' + err.message); }
    await fermer(p, ou);
  }
  // 8. à 4 ans on ne lit pas : la voix dit la consigne, nomme les dessins et le bouton à toucher ; elle se réécoute, et se tait
  ou = 'voix à 4 ans';
  p = await ouvrir(nav, { avant: function () { window.__dit = []; Object.defineProperty(window, 'speechSynthesis', { value: { getVoices: function () { return []; }, addEventListener: function () {}, cancel: function () { window.__dit.push('[stop]'); }, speak: function (u) { window.__dit.push(u.text); } } }); } });
  var entendre = async function (re, quoi) { await pause(250); var l = await p.evaluate(function () { var d = window.__dit; window.__dit = []; return d; }); if (!l.some(function (t) { return re.test(t); })) souci(ou + ', ' + quoi + ' : ' + l.join(' / ')); };
  await toucher(p, '.age[data-age="4"]', ou); await entendre(/Touche une maison/, 'la ville');
  await toucher(p, '#missions .pin:nth-child(1)', ou); await entendre(/Que lui faut-il.*, ou une? .*Touche la bonne image/, 'la question nomme les dessins');
  await toucher(p, '#reponses .option:not([data-bon])', ou); await entendre(/Ça, c’est .* sert/, 'l’erreur');
  await toucher(p, '#redire', ou); await entendre(/Ça, c’est .*Que lui faut-il/, 'réécouter après une erreur');
  await toucher(p, '#reponses .option[data-bon]', ou); await entendre(/Oui !.*flèche rouge/, 'la réussite');
  await toucher(p, '#redire', ou); await entendre(/Oui !.*flèche rouge/, 'réécouter la réussite');
  for (k = 0; k < 3; k++) { await toucher(p, '#suivant', ou); await pause(150); await toucher(p, '#reponses .option[data-bon]', ou); await pause(150); }
  await toucher(p, '#suivant', ou); await entendre(/Mission réussie.*paquet.*bouton vert/, 'la fin'); await inspecter(p, ou + ' (bravo)');
  await toucher(p, '#redireBravo', ou); await entendre(/Mission réussie/, 'réécouter la fin');
  await toucher(p, '#versVille', ou); await entendre(/^\[stop\]$/, 'quitter la fait taire');
  await toucher(p, '#son', ou); await entendre(/^\[stop\]$/, 'couper le son la fait taire');
  await toucher(p, '#missions .pin:nth-child(2)', ou); await pause(300);
  if (await p.evaluate(function () { return window.__dit.some(function (t) { return t !== '[stop]'; }); })) souci(ou + ' : elle parle, son coupé');
  await fermer(p, ou);
  // 9. lien retour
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
  await reaction('ville', '.age[data-age="4"]'); await scene('ville');
  await reaction('jeu', '#missions .pin:nth-child(1)'); await scene('en jeu, au repos');
  await reaction('aide (erreur)', '#reponses .option:not([data-bon])'); await scene('en jeu, aide affichée', null, 2000);
  await reaction('bravo (bonne réponse)', '#reponses .option[data-bon]'); await scene('en jeu, explication', null, 2000);
  await toucher(p, '#suivant', 'mesure');
  for (var k = 0; k < 3; k++) { await pause(400); await toucher(p, '#reponses .option[data-bon]', 'mesure'); await pause(300); if (k < 2) await toucher(p, '#suivant', 'mesure'); }
  var bs = await p.locator('#suivant').boundingBox();
  await scene('fête', function () { return p.touchscreen.tap(bs.x + 20, bs.y + 20); }, 3500);
  await reaction('ville (depuis la fête)', '#versVille');
  await fermer(p, 'mesure');
  process.stdout.write(JSON.stringify(R, null, 1) + '\n');
}

(async function () {
  var nav = await require('playwright').chromium.launch();
  if (args.indexOf('--mesure') >= 0) { await mesure(nav); await nav.close(); return; }
  if (dossier) fs.mkdirSync(dossier, { recursive: true });
  for (var t = 0; t < (args.indexOf('--sans-parcours') >= 0 ? 0 : TAILLES.length); t++) for (var ia = 0; ia < AGES.length; ia++) {
    var age = AGES[ia], n = await parcours(nav, TAILLES[t][0], TAILLES[t][1], age);
    console.log(age + ' ans, ' + TAILLES[t].join('×') + ' : ' + n + ' consignes différentes jouées');
  }
  if (args.indexOf('--sans-epreuves') < 0) await epreuves(nav);
  await nav.close();
  console.log(soucis.length ? soucis.length + ' anomalie(s)' : 'Tout est bon.');
  process.exit(soucis.length ? 1 : 0);
})();
