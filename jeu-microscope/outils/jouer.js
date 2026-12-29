// Joue réellement « Le microscope magique » dans Chromium (Playwright), au toucher : toutes les missions des deux âges,
// à cinq tailles d'écran (en parallèle), avec une erreur volontaire au début de chaque mission (pour lire l'aide), puis des épreuves
// (double toucher, deux doigts, sauvegarde abîmée, stockage interdit, pas de voix, pas de paquet de cartes, rechargement,
// mouvement réduit, son coupé). Sort avec le code 1 à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   node jeu-microscope/outils/jouer.js [dossier des captures]      options : --vite (une taille)  --taille=390x844  --sans-epreuves  --sans-parcours  --calme (mouvement réduit seul)
// node jeu-microscope/outils/jouer.js --mesure   : fluidité, processeur ralenti 4 fois (JSON sur la sortie standard)
'use strict';
var fs = require('fs'), path = require('path');
var URL_JEU = process.env.JEU_URL || 'http://localhost:8811/jeu-microscope/';
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var args = process.argv.slice(2), dossier = args.filter(function (a) { return a[0] !== '-'; })[0] || '';
var uneTaille = (args.filter(function (a) { return /^--taille=/.test(a); })[0] || '').slice(9);
if (uneTaille) TAILLES = [uneTaille.split('x').map(Number)]; else if (args.indexOf('--vite') >= 0) TAILLES = [TAILLES[0]];
var soucis = [], POLICE = process.env.JEU_POLICE || '';   // JEU_POLICE=dossier contenant baloo.css et ses .ttf : pour mesurer avec la vraie police sans réseau
function souci(t) { if (soucis.indexOf(t) < 0) { soucis.push(t); console.error('  !! ' + t); } }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

async function ouvrir(nav, o) {
  o = o || {};
  var ctx = await nav.newContext({ viewport: { width: o.w || 1180, height: o.h || 820 }, deviceScaleFactor: 1, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var p = await ctx.newPage(); p.erreurs = [];
  p.on('pageerror', function (e) { p.erreurs.push('exception : ' + e.message); });
  p.on('console', function (m) { if (m.type() === 'error' && !/Failed to load resource|net::ERR/i.test(m.text())) p.erreurs.push('console : ' + m.text()); });
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { var n = /googleapis/.test(r.request().url()) ? 'baloo.css' : path.basename(r.request().url()); return POLICE && fs.existsSync(path.join(POLICE, n)) ? r.fulfill({ path: path.join(POLICE, n), headers: { 'access-control-allow-origin': '*', 'content-type': /css/.test(n) ? 'text/css' : 'font/ttf' } }) : r.abort(); });
  if (o.sansPaquet) await ctx.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  if (o.avant) await p.addInitScript(o.avant, o.arg);
  p.calme = !!o.calme; await p.goto(URL_JEU, { waitUntil: 'load' }); await pause(150);
  return p;
}
async function fermer(p, ou) { p.erreurs.forEach(function (e) { souci(ou + ' : ' + e); }); await p.context().close(); }
function etat(p) { return p.evaluate(function () { return window.Micro.etat(); }); }

// ce qu'un œil verrait : débordement, bouton hors écran ou trop petit, texte coupé
async function inspecter(p, ou) {
  var l = await p.evaluate(function () {
    var r = [], W = innerWidth, H = innerHeight, de = document.documentElement;
    if (de.scrollWidth > W + 1) r.push('la page déborde en largeur (' + de.scrollWidth + ' > ' + W + ')');
    if (de.scrollHeight > H + 1) r.push('la page déborde en hauteur (' + de.scrollHeight + ' > ' + H + ')');
    function vu(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && +s.opacity > 0.05; }
    Array.prototype.forEach.call(document.querySelectorAll('button, a, [data-cible], .objet, .etape, .roue, .oculaire'), function (e) {
      if (!vu(e) || e.closest('[hidden]')) return;
      if (e.closest('#carte')) { var bc = e.getBoundingClientRect(); if (bc.right > W + 1 || Math.min(bc.width, bc.height) < 43.5) r.push('carte : cible hors écran ou trop petite'); return; }
      var b = e.getBoundingClientRect(), nom = e.id ? '#' + e.id : '.' + String(e.className).split(' ')[0];
      if (b.left < -4 || b.top < -4 || b.right > W + 4 || b.bottom > H + 4) r.push(nom + ' sort de l’écran (' + [b.left, b.top, b.right, b.bottom].map(Math.round) + ')');
      if (Math.round(Math.min(b.width, b.height)) < 44 && !e.classList.contains('pale')) r.push(nom + ' : cible de ' + Math.round(b.width) + ' × ' + Math.round(b.height) + ' px');
    });
    Array.prototype.forEach.call(document.querySelectorAll('main p, main b, main span, main h1, main h2, main th, main td, main i, #barre *'), function (e) {
      if (!vu(e) || e.closest('[hidden]') || !e.textContent.trim()) return;
      var s = getComputedStyle(e), b = e.getBoundingClientRect(), dansCarte = !!e.closest('#carte');
      if ((s.overflowX !== 'visible' || s.overflowY !== 'visible') && (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + 2)) r.push('texte coupé : « ' + e.textContent.trim().slice(0, 40) + ' »');
      if (b.width && (b.right > W + 1 || b.left < -1 || b.bottom > H + 1 && !dansCarte)) r.push('texte hors écran : « ' + e.textContent.trim().slice(0, 40) + ' »');
      // un texte qui dépasse de sa carte
      var c = e.closest('button, .sujet, .objet, #bulle, .modele-carte, .largeur');
      if (c && c !== e) { var cb = c.getBoundingClientRect(); if (b.right > cb.right + 2 || b.left < cb.left - 2 || b.bottom > cb.bottom + 3 || b.top < cb.top - 3) r.push('texte qui dépasse de sa carte : « ' + e.textContent.trim().slice(0, 40) + ' »'); }
    });
    return r;
  });
  l.forEach(function (x) { souci(ou + ' : ' + x); });
}
async function toucher(p, sel, ou) {
  var h = typeof sel === 'string' ? p.locator(sel).first() : sel;
  try { await h.waitFor({ state: 'visible', timeout: 6000 }); } catch (e) { souci(ou + ' : cible introuvable ' + sel); return false; }
  if (/tuile|plusDifficile/.test(sel)) await h.evaluate(function (x) { x.scrollIntoView({ block: 'center' }); });   // la carte des missions défile sur un petit écran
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

async function taper(p, q) { await p.touchscreen.tap(q[0], q[1]); }
async function ligneAide(p, ou) { if (!(await p.locator('#aide').isVisible()) || (await p.locator('#aide').textContent()).length < 12) souci(ou + ' : pas d’aide après une erreur'); await inspecter(p, ou + ' (aide)'); }
// faire glisser une molette de « px » pixels, en plusieurs fois s'il le faut
async function tourner(p, sel, px) {
  var b = await p.locator(sel + ' .roue').boundingBox(), y = b.y + b.height / 2, m = b.width * 0.8;
  while (Math.abs(px) > 0.5) { var d = Math.max(-m, Math.min(m, px)), x = d > 0 ? b.x + b.width * 0.1 : b.x + b.width * 0.9; await p.mouse.move(x, y); await p.mouse.down(); for (var k = 1; k <= 5; k++) await p.mouse.move(x + d * k / 5, y); await p.mouse.up(); px -= d; }
}
async function finger(p) { if (!p.cdp) p.cdp = await p.context().newCDPSession(p); return p.cdp; }
// les scènes où l'on agit : une faute volontaire si demandé, puis la réussite. Rend vrai si la faute a bien compté comme une faute.
var JOUER = {
  loupe: async function (p, ou, fauter, e) {
    if (fauter) { var autre = Object.keys(e.scene.ou).filter(function (k) { return k !== e.scene.bon; })[0]; await taper(p, e.scene.ou[autre]); await pause(520); await ligneAide(p, ou); e = await etat(p); }
    await taper(p, e.scene.ou[e.scene.bon]);
  },
  plongee: async function (p, ou, fauter, e) {
    if (fauter && await p.locator('.oculaire').count() && !(await p.locator('.reponses').count())) { var o = await p.locator('.oculaire').boundingBox(); await taper(p, [o.x + o.width / 2, o.y + o.height / 2]); await pause(80); if (!(await p.locator('#aide').isVisible())) souci(ou + ' : toucher trop tôt n’est pas expliqué'); }
    var b = await p.locator('.plonger').boundingBox(), x = b.x + b.width / 2, y = b.y + b.height / 2, n = 0;
    if (p.calme) while (!(e = await etat(p)).scene.arrive && n++ < 40) { await taper(p, [x, y]); await pause(30); }
    else { await p.mouse.move(x, y); await p.mouse.down(); e = await attendre(p, function (s) { return s.scene && s.scene.arrive; }, 15000, ou, 'la plongée n’arrive pas'); await p.mouse.up(); }
    await pause(450); await inspecter(p, ou + " (arrivée)"); e = await etat(p);
    var rep = await p.locator('.reponses .carte').count(), rate = false;
    if (rep) { if (fauter) { await toucher(p, '.reponses .carte:not([data-v="' + e.bon + '"])', ou); await pause(500); await ligneAide(p, ou); rate = true; } await toucher(p, '.reponses .carte[data-v="' + e.bon + '"]', ou); return rate; }
    if (!e.scene.cible) { souci(ou + ' : la cible n’est pas visible'); throw new Error('cible'); }
    if (fauter && e.scene.vide) { await taper(p, e.scene.vide); await pause(500); await ligneAide(p, ou); rate = true; e = await etat(p); }
    await taper(p, e.scene.cible); return rate;
  },
  suivre: async function (p, ou, fauter, e) {
    var c = await finger(p), t0 = Date.now(), q = e.scene.cible; await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: q[0], y: q[1], id: 1 }] });
    while (Date.now() - t0 < 25000) { e = await etat(p); if (e.attend || !e.scene) break; q = e.scene.cible; await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: q[0] + 6 * Math.random(), y: q[1] + 6 * Math.random(), id: 1 }] }); await pause(60); }
    await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  },
  nettete: async function (p, ou, fauter, e) { for (var k = 0; k < 4 && e.scene && !e.attend && Math.abs(e.scene.ecart) > 20; k++) { await tourner(p, '.molette', e.scene.ecart); await pause(60); e = await etat(p); } },
  microscope: async function (p, ou, fauter, e) {
    if (fauter) { await toucher(p, '.objectif[data-o="40"]', ou); await pause(500); await ligneAide(p, ou); }
    for (var o of [4, 10, 40]) {
      await toucher(p, '.objectif[data-o="' + o + '"]', ou); await pause(80); e = await etat(p); if (e.scene.ob !== o) { souci(ou + ' : objectif ' + o + ' refusé'); throw new Error('objectif'); }
      if (fauter) { await toucher(p, '#net', ou); await pause(500); await ligneAide(p, ou); if (o === 40) { await tourner(p, '.molette.forte', 40); await pause(100); if (Math.abs((await etat(p)).scene.z - e.scene.z) > 0.001) souci(ou + ' : la grosse vis tourne à × 40'); } }
      if (o !== 40) await tourner(p, '.molette.forte', Math.round((await etat(p)).scene.ecart.grosse)); await tourner(p, '.molette.fine', (await etat(p)).scene.ecart.petite); await inspecter(p, ou + ' × ' + o); await toucher(p, '#net', ou); await pause(60);
    }
    return fauter;
  },
  vivier: async function (p, ou, fauter, e) {
    if (fauter) { var autre = Object.keys(e.scene.ou).filter(function (k) { return k !== e.scene.bon; })[0]; await taper(p, e.scene.ou[autre]); await pause(500); await ligneAide(p, ou); e = await etat(p); }
    await taper(p, e.scene.ou[e.scene.bon]); return fauter;
  },
  planche: async function (p, ou, fauter, e) {
    if (fauter) { await taper(p, e.scene.ou[e.scene.bon === 'noyau' ? 'vacuole' : 'noyau']); await pause(500); await ligneAide(p, ou); e = await etat(p); }
    await taper(p, e.scene.ou[e.scene.bon]); return fauter;
  },
  lame: async function (p, ou, fauter, e) {
    if (fauter) { await toucher(p, '.outil[data-v="' + e.scene.leurre + '"]', ou); await pause(500); await ligneAide(p, ou); await toucher(p, '.outil[data-v="lamelle"]', ou); await pause(300); }
    for (var k = 0; k < 8 && !(e = await etat(p)).attend; k++) { await toucher(p, '.outil[data-v="' + e.scene.prochain + '"]', ou); await pause(60); } return fauter;
  },
  echelle: async function (p, ou, fauter, e) {
    if (fauter) { await toucher(p, '.marche[data-v="' + (e.scene.bon ? e.scene.bon - 1 : 1) + '"]', ou); await toucher(p, '#verifier', ou); await pause(500); await ligneAide(p, ou); }
    await toucher(p, '.marche[data-v="' + e.scene.bon + '"]', ou); await pause(40); await toucher(p, '#verifier', ou); return fauter;
  }
};

// une manche : erreur volontaire si demandé, puis la bonne réponse
async function manche(p, ou, fauter, vues) {
  var e = await attendre(p, function (x) { return x.ecran === 'fin' || (x.type && !x.verrou && !x.attend); }, 12000, ou, 'la manche n’arrive pas');
  if (e.ecran === 'fin') return e; await pause(60);
  var consigne = await p.locator('#consigne').textContent();
  if (vues) vues[consigne] = 1;
  if (!consigne.trim()) souci(ou + ' : consigne vide');
  ou += ' « ' + consigne.slice(0, 40) + ' »'; await inspecter(p, ou);
  if (JOUER[e.type]) { e = await etat(p); if (e.scene) fauter = !!(await JOUER[e.type](p, ou, fauter, e)); }
  else if (e.type === 'choix') {
    var nb = await p.locator('#scene .carte[data-v="' + e.bon + '"]').count();
    if (nb !== 1) souci(ou + ' : ' + nb + ' carte(s) portent la bonne réponse');
    if (fauter) { await toucher(p, '#scene .carte:not([data-v="' + e.bon + '"])', ou); await pause(500); await ligneAide(p, ou); if ((await etat(p)).acquis !== e.acquis) souci(ou + ' : une erreur a fait gagner une étoile'); }
    await toucher(p, '#scene .carte[data-v="' + e.bon + '"]', ou);
  } else if (e.type === 'tri') {
    if (fauter) { await toucher(p, '#scene .bac:not([data-v="' + e.bon + '"])', ou); await pause(500); await ligneAide(p, ou); await glisserVers(p, '#scene .objet', '#scene .bac[data-v="' + e.bon + '"]'); }
    else await toucher(p, '#scene .bac[data-v="' + e.bon + '"]', ou);
  } else if (e.type === 'ordre') {
    var suite = e.suite.slice(); if (fauter) { var t = suite[0]; suite[0] = suite[1]; suite[1] = t; }
    for (var tour = 0; tour < 2; tour++) {
      for (var i = 0; i < suite.length; i++) if (await p.locator('#scene .reserve .etape[data-v="' + suite[i] + '"]').count()) { await toucher(p, '#scene .reserve .etape[data-v="' + suite[i] + '"]', ou); await pause(40); }
      if (e.age > 4) { await inspecter(p, ou + ' (rangé)'); await toucher(p, '#verifier', ou); }
      if (!fauter || tour) break;
      await pause(e.age === 4 ? 900 : 300); await ligneAide(p, ou);
      await attendre(p, function (x) { return !x.verrou; }, 4000, ou, 'les cartes fausses ne reviennent pas'); await pause(100); suite = e.suite.slice();
    }
  }
  var f = await attendre(p, function (x) { return x.attend || x.ecran === 'fin'; }, 5000, ou, 'la bonne réponse n’est pas reconnue');
  if (f.attend) {
    var fait = await p.locator('#aide').textContent();
    if (fait.length < 12) souci(ou + ' : rien à retenir après la réussite');
    await pause(420);   // l'objet rangé finit de rejoindre sa place, et « Continuer » accepte le toucher
    await inspecter(p, ou + ' (explication)'); if (p.cap) { var cap = p.cap; p.cap = null; await cap('jeu'); }
    if (!fauter && f.acquis !== e.acquis + 1) souci(ou + ' : réussite du premier coup non comptée');
    if (fauter && f.acquis !== e.acquis) souci(ou + ' : étoile gagnée malgré l’erreur');
    // à 4 ans (et après un rangement réussi), le jeu passe tout seul à la suite : on ne touche « Continuer » que s'il est encore là
    if ((await etat(p)).attend) { var bs = await p.locator('#suite').boundingBox(); if (bs) await p.touchscreen.tap(bs.x + bs.width / 2, bs.y + bs.height / 2); }
  }
  return f;
}
async function mission(p, age, i, ou, capture, vues) {
  await pause(400); await toucher(p, '#missions .tuile[data-i="' + i + '"]', ou);
  var e, n = 0; p.cap = capture; await pause(380);   // un écran neuf ignore les touchers pendant un tiers de seconde
  do {
    e = await manche(p, ou, n === 0, vues); n++;
    if (n > 60) { souci(ou + ' : mission sans fin'); throw new Error('sans fin'); }
  } while (e.ecran !== 'fin');
  await pause(500); await inspecter(p, ou + ' (fin)');
  return n;
}
// la troisième série s'ouvre quand toutes les missions de la deuxième sont réussies
function SEPT() { if (localStorage.getItem('microscope-magique-1')) return; var f = {}; ['instrument', 'lame', 'point', 'cellule', 'mare', 'yaourt', 'moisi', 'familles', 'cristaux', 'echelle', 'calculs', 'voyage7'].forEach(function (m) { f[m] = 1; }); localStorage.setItem('microscope-magique-1', JSON.stringify({ son: true, faits: { 4: {}, 7: f } })); }
async function parcours(nav, w, h, age, calme) {
  var ou0 = age + ' ans ' + w + '×' + h + (calme ? ' (mouvement réduit)' : ''), p = await ouvrir(nav, { w: w, h: h, calme: calme, avant: age === 9 ? SEPT : null }), vues = {};
  function cap(nom) { return dossier ? p.screenshot({ path: path.join(dossier, w + 'x' + h + '-' + age + '-' + nom + '.png') }) : Promise.resolve(); }
  try {
    await inspecter(p, ou0 + ' accueil'); if (age === 4) { await pause(calme ? 100 : 2500); await cap('accueil'); }
    await pause(400); await toucher(p, '.age[data-age="' + (age === 9 ? 7 : age) + '"]', ou0); await pause(300);
    if (age === 9) { await pause(400); await inspecter(p, ou0 + ' carte 7'); await cap('carte7'); await toucher(p, '#plusDifficile', ou0); await pause(300); }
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
    var mem = await p.evaluate(function () { return JSON.parse(localStorage.getItem('microscope-magique-1')); });
    if (Object.keys(mem.faits[age]).length !== nbm) souci(ou0 + ' : sauvegarde incomplète');
    // rechargement : tout est gardé ; rejouer une mission ne redonne pas de paquet
    await p.reload(); await pause(500); await toucher(p, '.age[data-age="' + (age === 9 ? 7 : age) + '"]', ou0); await pause(400); if (age === 9) { await toucher(p, '#plusDifficile', ou0); await pause(300); }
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
  var TOUT = function () { if (localStorage.getItem('microscope-magique-1')) return; var f = { 4: {}, 7: {} }; ['loupe', 'grosplan', 'tailles', 'plongee', 'suivre', 'nettete', 'habitants', 'yeux', 'depres'].forEach(function (m) { f[4][m] = 1; }); ['instrument', 'lame', 'point', 'cellule', 'mare', 'yaourt', 'moisi', 'familles', 'cristaux', 'echelle', 'calculs'].forEach(function (m) { f[7][m] = 1; }); localStorage.setItem('microscope-magique-1', JSON.stringify({ son: true, faits: f })); };
  async function aller(q, age, i, nom) { await pause(400); await toucher(q, '.age[data-age="' + age + '"]', nom); await pause(450); await toucher(q, '.tuile[data-i="' + i + '"]', nom); await pause(400); return etat(q); }
  // 1. double toucher sur la bonne réponse : une seule étoile ; double toucher sur « Continuer » : une seule manche passée
  ou = 'double toucher'; p = await ouvrir(nav, { avant: TOUT }); e = await aller(p, 7, 6, ou);
  var b = await p.locator('#scene .carte[data-v="' + e.bon + '"]').boundingBox(), c = await finger(p);
  await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20);
  e = await etat(p); if (e.acquis !== 1) souci(ou + ' : ' + e.acquis + ' étoiles pour une réponse');
  await pause(400); b = await p.locator('#suite').boundingBox(); await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20); await pause(200);
  e = await etat(p); if (e.acquis !== 1 || e.attend) souci(ou + ' sur Continuer : état ' + JSON.stringify(e));
  // 2. deux doigts en même temps : la bonne et une mauvaise ; puis un doigt posé en plus pendant une plongée
  var bon = await p.locator('#scene .carte[data-v="' + e.bon + '"]').boundingBox(), faux = await p.locator('#scene .carte:not([data-v="' + e.bon + '"])').first().boundingBox();
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: bon.x + 30, y: bon.y + 30, id: 1 }, { x: faux.x + 30, y: faux.y + 30, id: 2 }] });
  await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(300);
  e = await etat(p); if (e.acquis > 2) souci('deux doigts : ' + e.acquis + ' étoiles');
  await toucher(p, '#maison', ou); await pause(450); await toucher(p, '.tuile[data-i="11"]', ou); await pause(400);
  b = await p.locator('.plonger').boundingBox(); var x = b.x + b.width / 2, y = b.y + b.height / 2, c0 = (await etat(p)).scene.champ;
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: x, y: y, id: 1 }] }); await pause(250);
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: x, y: y, id: 1 }, { x: x + 25, y: y + 20, id: 2 }] }); await pause(250);
  await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(900); var c1 = (await etat(p)).scene.champ; await pause(400); var c2 = (await etat(p)).scene.champ;
  if (!(c1 < c0 * 0.8)) souci('deux doigts sur Plonger : le zoom n’avance pas'); if (Math.abs(c2 - c1) > c1 * 0.005) souci('deux doigts sur Plonger : le zoom ne s’arrête plus');
  // un doigt qui tremble sur l'échelle, et un doigt qui glisse hors d'elle
  await toucher(p, '#maison', ou); await pause(450); await toucher(p, '.tuile[data-i="9"]', ou); await pause(400); e = await etat(p); var ma = await p.locator('.marche[data-v="' + e.scene.bon + '"]').elementHandle(); await ma.waitForElementState('stable'); b = await ma.boundingBox(); x = b.x + b.width / 2; y = b.y + b.height / 2;
  await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: x, y: y, id: 1 }] }); for (var q = 0; q < 12; q++) await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: x + 9 * Math.sin(q), y: y + 9 * Math.cos(q * 2), id: 1 }] }); for (q = 1; q <= 12; q++) { await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: x, y: y - 25 * q, id: 1 }] }); await pause(16); } await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(500);      // la vitesse d'un vrai doigt : après un doigt qui saute 300 px d'un coup, le navigateur croit à un long défilement et avale le toucher suivant
  await toucher(p, '#verifier', ou); await pause(150); if (!(await etat(p)).attend) souci('doigt qui tremble : l’échelle a changé de marche');
  // 3. retour aux missions en pleine manche puis relance : pas de minuterie fantôme
  await toucher(p, '#maison', 'retour'); await pause(450); await toucher(p, '.tuile[data-i="0"]', 'retour'); await pause(2600);
  e = await etat(p); if (e.ecran !== 'jeu' || e.acquis !== 0 || e.verrou) souci('retour en cours de manche : état ' + JSON.stringify(e));
  await fermer(p, 'double toucher');
  // 3 bis. quand rien ne bouge, plus une image n'est demandée ; onglet caché non plus
  ou = 'images au repos'; p = await ouvrir(nav, { avant: function () { var r = window.requestAnimationFrame; window.__n = 0; window.requestAnimationFrame = function (f) { window.__n++; return r.call(window, f); }; var f = { 4: {}, 7: {} }; for (var i = 0; i < 1; i++) f[4].x = 1; } });
  async function images(ms) { await p.evaluate(function () { window.__n = 0; }); await pause(ms); return p.evaluate(function () { return window.__n; }); }
  var n = await images(500); if (n < 5) souci(ou + ' : la plongée de l’accueil ne se joue pas');
  await p.evaluate(function () { Object.defineProperty(document, 'hidden', { configurable: true, get: function () { return true; } }); document.dispatchEvent(new Event('visibilitychange')); }); await pause(100); n = await images(500); if (n) souci(ou + ' : ' + n + ' images onglet caché');
  await p.evaluate(function () { Object.defineProperty(document, 'hidden', { configurable: true, get: function () { return false; } }); document.dispatchEvent(new Event('visibilitychange')); }); await pause(100); n = await images(500); if (n < 5) souci(ou + ' : l’animation ne reprend pas au retour');
  await p.evaluate(function () { var M = window.Missions, f = { 4: {}, 7: {} }; [4, 7].forEach(function (a) { M[a].forEach(function (m) { f[a][m.id] = 1; }); }); localStorage.setItem('microscope-magique-1', JSON.stringify({ son: false, faits: f })); }); await p.reload();
  for (var cas0 of [[4, 0], [4, 1], [4, 5], [7, 2], [7, 3], [7, 9]]) { await aller(p, cas0[0], cas0[1], ou); await pause(500); n = await images(400); if (n) souci(ou + ' : ' + n + ' images demandées pour rien, ' + cas0[0] + ' ans mission ' + (cas0[1] + 1)); await toucher(p, '#maison', ou); await pause(400); await toucher(p, '#maison', ou); }
  await fermer(p, ou);
  // 3 ter. l'exploration libre, dans les deux mondes, aller et retour
  ou = 'exploration libre'; p = await ouvrir(nav, { w: 844, h: 390 }); await pause(400); await toucher(p, '.age[data-age="7"]', ou); await pause(450); await toucher(p, '#libre', ou); await pause(400); var dits = {};
  for (var m0 = 0; m0 < 2; m0++) { for (var sel of ['.plonger', '.remonter']) { b = await p.locator(sel).boundingBox(); await p.mouse.move(b.x + b.width / 2, b.y + b.height / 2); await p.mouse.down(); for (var u = 0; u < 24; u++) { await pause(400); dits[await p.locator('#consigne').textContent()] = 1; if (u % 4 === 0) await inspecter(p, ou); } await p.mouse.up(); } await toucher(p, '#autreMonde', ou); await pause(200); }
  if (Object.keys(dits).length < 12) souci(ou + ' : seulement ' + Object.keys(dits).length + ' légendes vues'); await fermer(p, ou);
  p = await ouvrir(nav, {});
  // 4. son coupé : gardé après rechargement
  await pause(400); await toucher(p, '#son', 'son'); await p.reload(); await pause(200);
  if (await p.locator('#son').getAttribute('aria-pressed') !== 'true') souci('son coupé non gardé');
  await fermer(p, 'double toucher');
  // 5. sauvegardes abîmées
  var abimes = ['{', 'null', '[]', '42', '"x"', '{"faits":null}', '{"faits":{"4":7,"7":"x"}}', '{"faits":{"4":[1,2],"7":null},"son":"non"}', '{"faits":{"4":{"zzz":1}}}'];
  for (var k = 0; k < abimes.length; k++) {
    ou = 'sauvegarde abîmée ' + abimes[k];
    p = await ouvrir(nav, { avant: function (v) { try { if (!sessionStorage.getItem('pose')) { localStorage.setItem('microscope-magique-1', v); sessionStorage.setItem('pose', '1'); } } catch (e) { /* rien */ } }, arg: abimes[k] });
    try {
      for (var age = 4; age <= 7; age += 3) {
        await pause(400); await toucher(p, '.age[data-age="' + age + '"]', ou); await pause(150);
        if (!(await p.locator('#missions .tuile:not([disabled])').count())) souci(ou + ' : aucune mission ouverte à ' + age + ' ans');
        if (age === 4) { await mission(p, 4, 0, ou); await toucher(p, '#versCarte', ou); await pause(420); }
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
      await pause(400); await toucher(p, '.age[data-age="4"]', ou); await pause(200); await mission(p, 4, 0, ou);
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
  await c.send('Performance.enable'); await c.send('Emulation.setCPUThrottlingRate', { rate: +process.env.JEU_FREIN || 4 });
  async function compteurs() { var o = {}; (await c.send('Performance.getMetrics')).metrics.forEach(function (x) { o[x.name] = x.value; }); return o; }
  function r2(x) { return Math.round(x * 100) / 100; }
  async function scene(nom, action, ms) {
    var debut = Date.now(), a = await compteurs(); await p.evaluate(function () { window.__s.im = []; window.__s.lt = []; });
    if (action) await action(); await pause(ms || 3000);
    var s = await p.evaluate(function () { return window.__s; }), b = await compteurs(), ec = [], n = Math.max(1, s.im.length);
    for (var k = 1; k < s.im.length; k++) ec.push(s.im[k] - s.im[k - 1]);
    ec.sort(function (x, y) { return x - y; });
    R[nom] = { images: s.im.length, scriptParImageMs: r2(1000 * (b.ScriptDuration - a.ScriptDuration) / n), styleEtMiseEnPageParImageMs: r2(1000 * (b.RecalcStyleDuration - a.RecalcStyleDuration + b.LayoutDuration - a.LayoutDuration) / n),
      filOccupePourCent: r2(100 * (b.TaskDuration - a.TaskDuration) / ((Date.now() - debut) / 1000)), ecart95Ms: r2(ec[Math.floor(ec.length * 0.95)] || 0), longuesTaches: s.lt.length, plusLongueMs: Math.round(Math.max.apply(null, s.lt.concat(0))) };
  }
  async function reaction(nom, sel) {
    await pause(500); var b = await p.locator(sel).first().boundingBox();
    await p.evaluate(function () { window.__g = window.__s.guet(); });
    await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);
    R['toucher → ' + nom + ' (ms)'] = r2(await p.evaluate(function () { return window.__g; }));
  }
  await p.evaluate(function () { var f = { 4: {}, 7: {} }; [4, 7].forEach(function (a) { window.Missions[a].forEach(function (m) { f[a][m.id] = 1; }); }); localStorage.setItem('microscope-magique-1', JSON.stringify({ son: false, faits: f })); });
  await p.reload(); await pause(800); await scene('accueil (plongée automatique)');
  async function aller(age, i) { await toucher(p, '#maison', 'mesure'); await pause(500); if ((await etat(p)).ecran === 'carte') { await toucher(p, '#maison', 'mesure'); await pause(500); } await toucher(p, '.age[data-age="' + age + '"]', 'mesure'); await pause(700); await toucher(p, '.tuile[data-i="' + i + '"]', 'mesure'); await pause(1500); return etat(p); }
  await reaction('carte', '.age[data-age="7"]'); await scene('carte');
  await toucher(p, '#libre', 'mesure'); await pause(800);
  async function plonge(nom) { var b = await p.locator('.plonger').boundingBox(); await scene(nom, async function () { await p.mouse.move(b.x + 30, b.y + 30); await p.mouse.down(); }, 7000); await p.mouse.up(); await pause(600); }
  await plonge('plongée dans la mare, doigt posé'); await toucher(p, '#autreMonde', 'mesure'); await pause(600); await plonge('plongée dans la feuille, doigt posé');
  async function molette(nom, sel) {   // un va-et-vient de 3 s sur la molette
    var b = await p.locator(sel + ' .roue').boundingBox(), y = b.y + b.height / 2, m = b.x + b.width / 2;
    await scene(nom, async function () { await p.mouse.move(m, y); await p.mouse.down(); for (var t0 = Date.now(), q = 0; Date.now() - t0 < 3000; q++) { await p.mouse.move(m + b.width * 0.4 * Math.sin(q / 9), y); await pause(8); } await p.mouse.move(m + b.width * 0.4, y); await p.mouse.up(); }, 100);
  }
  await aller(4, 5); await molette('mise au point à 4 ans, molette tournée', '.molette');
  await aller(7, 2); await toucher(p, '.objectif[data-o="4"]', 'mesure'); await pause(500); await molette('mise au point à 7 ans, grosse vis tournée', '.molette.forte');
  await scene('microscope, au repos');
  await aller(4, 4); await scene('suivre la paramécie'); await aller(4, 6); await scene('la goutte et ses habitants');
  await fermer(p, 'mesure');
  process.stdout.write(JSON.stringify(R, null, 1) + '\n');
}

(async function () {
  var nav = await require('playwright').chromium.launch();
  if (args.indexOf('--mesure') >= 0) { await mesure(nav); await nav.close(); return; }
  if (dossier) fs.mkdirSync(dossier, { recursive: true });
  var file = [], LIBRES = +process.env.JEU_ENSEMBLE || Math.max(2, require('os').cpus().length);
  if (args.indexOf('--sans-parcours') < 0) { TAILLES.forEach(function (t) { file.push([t[0], t[1], 4], [t[0], t[1], 7], [t[0], t[1], 9]); }); if (args.indexOf('--calme') >= 0) file = []; if (args.indexOf('--calme') >= 0 || !uneTaille && args.indexOf('--vite') < 0) file.push([1180, 820, 4, true], [1180, 820, 7, true]); }
  var serie = +(args.filter(function (a) { return /^--serie=/.test(a); })[0] || '').slice(8) || 0; if (serie) file = file.filter(function (x) { return x[2] === serie; });   // --serie=9 : seulement cette série
  async function ouvrier() { var n, x, mien = await require('playwright').chromium.launch(); while ((x = file.shift())) { n = await parcours(mien, x[0], x[1], x[2], x[3]); console.log(x[2] + ' ans, ' + x[0] + '×' + x[1] + (x[3] ? ', mouvement réduit' : '') + ' : ' + n + ' consignes différentes jouées'); } await mien.close(); }
  var tous = []; for (var o = 0; o < Math.min(LIBRES, file.length); o++) tous.push(ouvrier());
  if (args.indexOf('--sans-epreuves') < 0) tous.push(epreuves(nav));
  await Promise.all(tous);
  await nav.close();
  console.log(soucis.length ? soucis.length + ' anomalie(s)' : 'Tout est bon.');
  process.exit(soucis.length ? 1 : 0);
})();
