// Joue réellement « La course des dragons » dans Chromium (Playwright), au toucher : toutes les missions des deux âges,
// à quatre tailles d'écran, avec une erreur volontaire au début de chaque mission, puis la course ; et des épreuves
// (double toucher, deux doigts, doigt qui tremble, glisser à la souris, sauvegardes abîmées, stockage interdit, sans voix,
// sans paquet de cartes, mouvement réduit, écran tourné, onglet caché). Sort avec le code 1 à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   node jeu-calcul/outils/jouer.js [dossier des captures]   options : --taille=390x844  --age=4  --parcours  --epreuves  --lent
// Dans le parcours, les pauses du jeu sont raccourcies quatre fois (--lent pour les laisser) ; les épreuves se jouent à vitesse réelle.
'use strict';
var fs = require('fs'), path = require('path');
var URL_JEU = process.env.JEU_URL || 'http://localhost:8811/jeu-calcul/';
var args = process.argv.slice(2), dossier = args.filter(function (a) { return a[0] !== '-'; })[0] || '';
function option(n) { return (args.filter(function (a) { return a.indexOf('--' + n + '=') === 0; })[0] || '').split('=')[1]; }
function a(n) { return args.indexOf('--' + n) >= 0; }
var TAILLES = option('taille') ? [option('taille').split('x').map(Number)] : [[1180, 820], [820, 1180], [844, 390], [390, 844]];
var AGES = option('age') ? [+option('age')] : [4, 7], POLICES = process.env.POLICES || '';   // POLICES : dossier où b.css et les fichiers de police ont été copiés
var soucis = [], petits = {};
function souci(t) { if (soucis.indexOf(t) < 0) { soucis.push(t); console.error('  !! ' + t); } }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

async function ouvrir(nav, o) {
  o = o || {};
  var ctx = await nav.newContext({ viewport: { width: o.w || 1180, height: o.h || 820 }, deviceScaleFactor: 1, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var p = await ctx.newPage(); p.erreurs = []; p.vite = o.vite;
  p.on('pageerror', function (e) { p.erreurs.push('exception : ' + e.message); });
  p.on('console', function (m) { if (m.type() === 'error' && !/net::ERR/i.test(m.text())) p.erreurs.push('console : ' + m.text()); });
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { if (!POLICES || !/googleapis/.test(r.request().url())) return r.abort(); r.fulfill({ contentType: 'text/css', body: fs.readFileSync(path.join(POLICES, 'b.css'), 'utf8').replace(/file:\/\/[^)]*\//g, 'http://polices.local/') }); });
  await ctx.route(/polices\.local/, function (r) { r.fulfill({ headers: { 'access-control-allow-origin': '*' }, contentType: 'font/woff2', body: fs.readFileSync(path.join(POLICES, path.basename(r.request().url()))) }); });
  if (o.sansPaquet) await ctx.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  if (o.vite) await p.addInitScript(function () { var s = window.setTimeout; window.setTimeout = function (f, ms) { return s(f, (ms || 0) / 4); }; var d = Date.now, d0 = d.call(Date); Date.now = function () { return d0 + (d.call(Date) - d0) * 4; }; var ts = Object.getOwnPropertyDescriptor(Event.prototype, 'timeStamp').get; Object.defineProperty(Event.prototype, 'timeStamp', { configurable: true, get: function () { return ts.call(this) * 4; } }); });
  if (o.avant) await p.addInitScript(o.avant, o.arg);
  await p.goto(URL_JEU, { waitUntil: 'load' }); await pause(150);
  return p;
}
async function fermer(p, ou) { p.erreurs.forEach(function (e) { souci(ou + ' : ' + e); }); await p.context().close(); }
function etat(p) { return p.evaluate(function () { return window.Dragons.etat(); }); }

// ce qu'un œil verrait : débordement, bouton hors écran, recouvert ou trop petit, texte coupé
async function inspecter(p, ou) {
  var r = await p.evaluate(function () {
    document.querySelectorAll('.jeton, .pion').forEach(function (e) { e.getAnimations().forEach(function (a) { a.finish(); }); });   // l'œuf en route est arrivé
    var r = [], W = innerWidth, H = innerHeight, de = document.documentElement, plusPetit = 999;
    if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) r.push('la page déborde (' + de.scrollWidth + ' × ' + de.scrollHeight + ')');
    function vu(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && +s.opacity > 0.05; }
    function nom(e) { return e.id ? '#' + e.id : '.' + String(e.className).split(' ').slice(0, 2).join('.'); }
    var carnet = document.querySelector('#ruses');
    document.querySelectorAll('button, a, .zone.active, .sujet, .jeton, .pion').forEach(function (e) {
      if (!vu(e) || e.closest('[hidden]') || carnet.contains(e)) return;
      var b = e.getBoundingClientRect(), bouton = e.matches('button, a, .zone');
      if (b.left < -4 || b.top < -4 || b.right > W + 4 || b.bottom > H + 4) r.push(nom(e) + ' sort de l’écran (' + [b.left, b.top, b.right, b.bottom].map(Math.round) + ')');
      if (bouton && Math.round(Math.min(b.width, b.height)) < 44) r.push(nom(e) + ' : cible de ' + Math.round(b.width) + ' × ' + Math.round(b.height) + ' px');
      if (e.classList.contains('jeton')) plusPetit = Math.min(plusPetit, b.width);
      if (bouton && !e.disabled) { var c = document.elementFromPoint(b.left + b.width / 2, b.top + b.height / 2); if (c && !e.contains(c) && !c.contains(e)) r.push(nom(e) + ' recouvert par ' + nom(c)); }
      var pl = e.closest('#plateau'); if (pl && !e.matches('.pion')) { var q = pl.getBoundingClientRect(); if (b.left < q.left - 2 || b.right > q.right + 2 || b.top < q.top - 2 || b.bottom > q.bottom + 2) r.push(nom(e) + ' sort du plateau'); }
    });
    document.querySelectorAll('main p, main b, main span, main h1, main h2, #calc, #bulle, #finSavoir, #metres').forEach(function (e) {
      if (!vu(e) || e.closest('[hidden]') || !e.textContent.trim() || carnet.contains(e) || e.closest('svg')) return;
      var b = e.getBoundingClientRect(), t = '« ' + e.textContent.trim().slice(0, 40) + ' »';
      if (b.width && (b.right > W + 1 || b.left < -1 || b.bottom > H + 1 || b.top < -1)) r.push('texte hors écran : ' + t);
      if (e.scrollWidth > e.clientWidth + 2 && e.clientWidth && getComputedStyle(e).display !== 'inline') r.push('texte trop large : ' + t);
      var c = e.parentElement.closest('button, #bulle, #plateau, header, .titre'); if (c && !e.matches('.jeton')) { var q = c.getBoundingClientRect(); if (b.right > q.right + 3 || b.left < q.left - 3 || b.bottom > q.bottom + 6 || b.top < q.top - 3) r.push('texte qui dépasse de ' + nom(c) + ' : ' + t); }
    });
    // les blocs du jeu ne se marchent pas dessus
    var l = ['#barre', '#guide', '#plateau', '#reponse'].map(function (s) { return document.querySelector(s); }).filter(vu);
    for (var i = 0; i < l.length; i++) for (var j = i + 1; j < l.length; j++) { var x = l[i].getBoundingClientRect(), y = l[j].getBoundingClientRect(); if (Math.min(x.right, y.right) - Math.max(x.left, y.left) > 2 && Math.min(x.bottom, y.bottom) - Math.max(x.top, y.top) > 2) r.push(nom(l[i]) + ' chevauche ' + nom(l[j])); }
    return { l: r, p: plusPetit };
  });
  r.l.forEach(function (x) { souci(ou + ' : ' + x); });
  if (r.p < 999 && /×/.test(ou.split(' ')[2])) { var t = ou.split(' ')[2]; petits[t] = Math.min(petits[t] || 999, Math.round(r.p)); }
}
async function toucher(p, sel, ou) {
  var h = p.locator(sel).first();
  try { await h.waitFor({ state: 'visible', timeout: 5000 }); } catch (e) { souci(ou + ' : cible introuvable ' + sel); throw new Error('bloqué'); }
  var b = await h.boundingBox(); await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);
}
async function attendre(p, f, ou, quoi, ms) {
  var t0 = Date.now(), e;
  while (Date.now() - t0 < (ms || 8000)) { e = await etat(p); if (f(e)) return e; await pause(25); }
  souci(ou + ' : ' + quoi + ' (bloqué : ' + JSON.stringify(e) + ')'); throw new Error('bloqué');
}
async function glisserVers(p, zone, vers, tremble) {
  var a = await p.locator('.zone[data-z="' + zone + '"] .jeton').last().boundingBox(), b = await p.locator('.zone[data-z="' + vers + '"]').boundingBox();
  var x0 = a.x + a.width / 2, y0 = a.y + a.height / 2, x1 = b.x + b.width / 2, y1 = b.y + b.height / 2;
  await p.mouse.move(x0, y0); await p.mouse.down();
  for (var k = 1; k <= 5; k++) await p.mouse.move(x0 + (x1 - x0) * k / 5 + (tremble ? (k % 2 ? 9 : -9) : 0), y0 + (y1 - y0) * k / 5);
  await p.mouse.up();
}
async function taper(p, n, ou) { for (var c of String(n)) await toucher(p, '#clavier [data-t="' + c + '"]', ou); await toucher(p, '#clavier [data-t="ok"]', ou); }

// une étape : la fausse réponse si demandé, puis la bonne
async function etape(p, e, ou, fauter) {
  var q = e.pas, k, z, n; await pause(a('lent') || !p.vite ? 270 : 70);
  async function aide(quoi) { await pause(80); var t = await p.locator('#aide').textContent(); if (!(await p.locator('#aide').isVisible()) || t.length < 12) souci(ou + ' : pas d’aide après ' + quoi); await inspecter(p, ou + ' (aide)'); }
  if (q.t === 'choix') {
    if (fauter) { await toucher(p, '#reponse .carte:not([data-v="' + q.bon + '"])', ou); await aide('un mauvais choix'); }
    if (await p.locator('#reponse .carte[data-v="' + q.bon + '"]').count() !== 1) souci(ou + ' : la bonne carte n’est pas unique');
    await toucher(p, '#reponse .carte[data-v="' + q.bon + '"]', ou);
  } else if (q.t === 'clavier') {
    if (fauter) { await taper(p, q.bon + 1, ou); await aide('un mauvais nombre'); if (!e.secours) return true; }   // de tête : le défi recommence avec les œufs
    await taper(p, q.bon, ou);
  } else if (q.t === 'pierre') { if (fauter) { await toucher(p, '.pierre[data-n="' + (q.bon - 1) + '"]', ou); await aide('une mauvaise pierre'); } await toucher(p, '.pierre[data-n="' + q.bon + '"]', ou); }
  else if (q.t === 'saut') {
    if (fauter) { await toucher(p, '#pret', ou); await aide('un mauvais saut'); }
    for (n = 0; n < 20; n++) { var s = await etat(p); if (s.position === q.vers) break; await toucher(p, '[data-saut="' + (q.vers > s.position ? 1 : -1) + '"]', ou); }
    await inspecter(p, ou + ' (droite)'); await toucher(p, '#pret', ou);
  } else if (q.t === 'touche') {
    if (fauter) { await toucher(p, '.zone[data-z="' + (q.bon === 'g' ? 'd' : 'g') + '"]', ou); await aide('un mauvais nid'); await pause(150); await inspecter(p, ou + ' (paires)'); await attendre(p, function (x) { return !x.verrou; }, ou, 'les nids ne reviennent pas'); }
    await toucher(p, '.zone[data-z="' + q.bon + '"]', ou);
  } else if (q.t === 'verse') {
    if (fauter) { var autre = ['x', 'y', 'z'].filter(function (i) { return q.bonne.indexOf(i) < 0; })[0]; await toucher(p, '.zone[data-z="' + autre + '"]', ou); await toucher(p, '.zone[data-z="' + q.bonne[0] + '"]', ou); await aide('deux mauvais nids'); await attendre(p, function (x) { return !x.verrou; }, ou, 'les nids restent bloqués'); }
    for (k of q.bonne) await toucher(p, '.zone[data-z="' + k + '"]', ou);
  } else if (q.t === 'mets') {
    if (fauter && q.bouton) { await toucher(p, '#pret', ou); await aide('« prêt » trop tôt'); }
    var glisse = fauter;   // la première fois en glissant, ensuite au toucher
    for (n = 0; n < 45; n++) {
      s = await etat(p); if (s.ip !== e.ip || s.verrou || s.attend) break; z = s.z;
      var vers = q.vers.filter(function (v) { return q.but[v] === undefined ? false : z[v] < q.but[v]; })[0]; if (!vers) break;
      var de = q.de.filter(function (d) { return z[d] > 0; })[0], avant = z[vers];
      if (glisse) { await glisserVers(p, de, vers, true); glisse = false; }
      else await toucher(p, q.vers.length > 1 ? '.zone[data-z="' + vers + '"]' : '.zone[data-z="' + de + '"] .jeton.' + q.quoi, ou);
      s = await etat(p); if (s.ip === e.ip && s.z[vers] !== avant + (q.quoi === 'd' ? 10 : 1)) { await pause(240); if ((await etat(p)).z[vers] === avant && n > 40) souci(ou + ' : l’objet ne bouge pas'); }
      if (a('lent')) await pause(60);
    }
    await inspecter(p, ou + ' (rangé)');
    if (q.bouton) await toucher(p, '#pret', ou);
  }
  return false;
}
async function mission(p, ou, fauter, cap, vues) {
  var reunis = null, e, dernier = -1, faute = fauter, n = 0, m = 0;
  for (;;) {
    e = await attendre(p, function (x) { return x.ecran === 'fin' || x.attend || (x.pas && !x.verrou); }, ou, 'le défi n’avance plus');
    if (e.ecran === 'fin') break;
    var oq = ou + ' [' + e.cle + ' ' + e.pas.t + ']';
    if (e.attend) {
      await pause(60); await inspecter(p, oq + ' (réussite)'); if ((await p.locator('#aide').textContent()).length < 8) souci(oq + ' : rien à retenir');
      if (cap && ++m === 2) await cap('bravo');
      var i0 = e.i; try { await p.locator('#suite').tap({ timeout: e.age === 4 ? 700 : 5000 }); } catch (x) { /* à 4 ans le jeu a pu continuer tout seul */ }
      await attendre(p, function (x) { return x.ecran === 'fin' || x.i > i0; }, oq, '« Continuer » ne répond pas'); continue;
    }
    if (e.i !== dernier) { dernier = e.i; if (vues) vues[e.cle] = 1; }
    await inspecter(p, oq); if (cap && e.i === 1 && e.ip === 0) await cap('jeu');
    await etape(p, e, oq, faute);
    if (faute && e.mission === 'reunir') reunis = [e.a, e.b];
    if (faute && cap) await cap('aide');
    if (++n > 90) { souci(ou + ' : mission sans fin'); throw new Error('bloqué'); }
    await attendre(p, function (x) { return x.ecran === 'fin' || x.attend || (!x.verrou && (x.ip !== e.ip || x.i !== e.i || x.secours !== e.secours)); }, oq, 'l’étape n’est pas validée'); if (faute && (await etat(p)).rate) faute = false;   // une étape où l'on ne peut pas se tromper : on se trompe à la suivante
  }
  if (faute) souci(ou + ' : aucune erreur n’a pu être faite');
  await pause(200); await inspecter(p, ou + ' (fin)');
  // après une erreur sur un calcul : la ruse de « Calculer malin » qui va bien pour lui ; sans erreur, rien
  var ru = await p.evaluate(function () { var x = document.querySelector('#ruse'); return x.hidden ? null : { h: x.getAttribute('href'), t: x.textContent.trim() }; });
  // réunir deux petits tas : deux pareils, ou un grand et un petit, ont leur image ; les autres, non
  if (reunis) { var mi = Math.min(reunis[0], reunis[1]), ma = Math.max(reunis[0], reunis[1]), du = mi === ma ? mi > 1 && ma < 7 && 'p-papillon' : mi < 4 && ma > 3 && 'p-panier'; if (du ? !ru || ru.h.slice(-du.length) !== du : ru) souci(ou + ' : ruse attendue pour ' + reunis.join(' et ') + ' : ' + (du || 'aucune') + ', proposée : ' + (ru && ru.h)); }
  if (ru) { p.ruses = p.ruses || {}; p.ruses[ru.h] = ru.t; if (!fauter) souci(ou + ' : une ruse est proposée sans aucune erreur'); }
}
// une île se rejoint par le bouton de son étape ; i : son rang dans la liste, ou son nom
const JEU = require('../defis.js');
// --etapes=12 : seulement les îles des étapes 1 et 2 (pour jouer les cinq étapes en plusieurs fois, côte à côte)
const ETAPES = (/--etapes=(\d+)/.exec(process.argv.join(' ')) || [])[1], voulue = function (m) { return !ETAPES || !m.marche || ETAPES.indexOf(m.marche) >= 0; };
async function ile(p, age, i, ou) {
  if (typeof i === 'string') i = JEU[age].findIndex(function (m) { return m.id === i; });
  await toucher(p, '.marche[data-k="' + JEU[age][i].marche + '"]', ou); await pause(60); await toucher(p, '.tuile[data-i="' + i + '"]', ou);
}
async function parcours(nav, w, h, age) {
  var ou0 = age + ' ans ' + w + '×' + h, p = await ouvrir(nav, { w: w, h: h, vite: !a('lent') }), vues = {};
  function cap(nom) { return dossier ? p.screenshot({ path: path.join(dossier, w + 'x' + h + '-' + age + '-' + nom + '.png') }) : Promise.resolve(); }
  try {
    await inspecter(p, ou0 + ' accueil');
    await toucher(p, '.age[data-age="' + age + '"]', ou0); await pause(100); await inspecter(p, ou0 + ' œufs'); await cap('oeufs');
    await toucher(p, '.couve[data-r="' + (age === 4 ? 'mousse' : 'prune') + '"]', ou0); await p.locator('#versCarte1').waitFor({ state: 'visible' }); await pause(80); await inspecter(p, ou0 + ' naissance'); await cap('naissance');
    await toucher(p, '#versCarte1', ou0); await pause(100); await inspecter(p, ou0 + ' carte'); await cap('carte');
    var nb = JEU[age].length, vus = 0;
    for (var k of age === 4 ? [0] : [1, 2, 3, 4, 5]) { await toucher(p, '.marche[data-k="' + k + '"]', ou0); await pause(60); await inspecter(p, ou0 + ' étape ' + k); await cap('etape' + k); vus += await p.locator('#missions .tuile').count(); }
    if (vus !== nb) souci(ou0 + ' : ' + vus + ' îles sur ' + nb);
    var aJouer = JEU[age].map(function (m, i) { return i; }).filter(function (i) { return voulue(JEU[age][i]); }), premiere = aJouer[0]; nb = aJouer.length;
    for (var i of aJouer) {
      var ou = ou0 + ' mission ' + (i + 1);
      await ile(p, age, i, ou);
      await mission(p, ou, true, (function (i) { return function (n) { return cap('m' + (i + 1) + '-' + n); }; })(i), vues);
      if (i === premiere + 1 || i === aJouer[nb - 1]) await cap('fin' + (i + 1));
      if (!(await p.locator('#paquet').isVisible())) souci(ou + ' : pas de paquet de cartes offert');
      await toucher(p, '#versCarte2', ou); await pause(70);
    }
    await inspecter(p, ou0 + ' carte finie'); await cap('carte-finie');
    await toucher(p, '#versCarnet', ou0); await pause(80); await inspecter(p, ou0 + ' carnet'); await cap('carnet'); if (await p.locator('.ruse:not([disabled])').count() !== nb) souci(ou0 + ' : ruses absentes du carnet');
    await toucher(p, '#maison', ou0);
    // deux courses : la première avec une erreur, la seconde sans faute bat le record
    for (var c = 0; c < 2; c++) { await toucher(p, c ? '#encore' : '#versCourse', ou0); await mission(p, ou0 + ' course ' + (c + 1), !c, c ? cap.bind(null, 'course') && function (n) { return cap('course-' + n); } : null); var t = await p.evaluate(function () { return document.querySelector('#finTitre').textContent; }); if (t.indexOf(c ? 'Vol parfait' : 'Quel beau vol') < 0) souci(ou0 + ' course ' + (c + 1) + ' : titre « ' + t + ' »'); }
    await cap('fin-course');
    // chaque ruse proposée s'ouvre sur le bon calcul, et ramène ici
    var adr = Object.keys(p.ruses || {}); if (!adr.length && age === 7) souci(ou0 + ' : aucune ruse proposée après les erreurs');
    for (var ad of adr) {
      var q = await p.context().newPage(), m = /calcul=(\d+)([pmx])(\d+)/.exec(ad); await q.goto(new URL(ad, URL_JEU).href); await q.waitForSelector('#page button'); var tx = (await q.locator('body').textContent()).replace(/\u00a0/g, ' ');
      if (!(await q.locator('#maison').isVisible()) || m && (tx.indexOf(m[1]) < 0 && !(function (r) { return r && !r.image; })(require('../../jeu-tables/ruses.js').sert(ad.split('#')[1], +m[1], { p: '+', m: '−', x: '×' }[m[2]], +m[3])) || p.ruses[ad].replace(/\u00a0/g, ' ') !== 'Une ruse pour ' + m[1] + { p: ' + ', m: ' − ', x: ' × ' }[m[2]] + m[3])) souci(ou0 + ' : la ruse ne va pas avec le calcul (' + p.ruses[ad] + ', ' + ad + ')');
      if (await q.locator('#retour').getAttribute('href') !== '../jeu-calcul/') souci(ou0 + ' : la ruse ne ramène pas au jeu'); await q.close();
    }
    var mem = await p.evaluate(function () { return JSON.parse(localStorage.getItem('course-dragons-1')); });
    if (Object.keys(mem[age].faits).length !== nb) souci(ou0 + ' : sauvegarde incomplète');
    await p.reload(); await pause(150); await toucher(p, '.age[data-age="' + age + '"]', ou0); await pause(100);
    vus = 0; for (k of age === 4 ? [0] : [1, 2, 3, 4, 5]) { await toucher(p, '.marche[data-k="' + k + '"]', ou0); await pause(60); vus += await p.locator('.tuile.faite').count(); }
    if (vus !== nb || await p.locator('.marche.faite').count() !== (age === 4 ? 1 : ETAPES ? ETAPES.length : 5)) souci(ou0 + ' : étoiles perdues au rechargement');
    await ile(p, age, premiere, ou0); await mission(p, ou0 + ' rejouée', false);
    if (await p.locator('#paquet').isVisible()) souci(ou0 + ' : un second paquet pour la même mission');
    var paquets = await p.evaluate(function (a) { return JSON.parse(localStorage.getItem('cartes-album-' + a)).paquets; }, age); if (paquets !== nb) souci(ou0 + ' : ' + paquets + ' paquets pour ' + nb + ' missions');
  } catch (e) { if (!/bloqué/.test(e.message)) souci(ou0 + ' : ' + e.message); await cap('ECHEC'); }
  await fermer(p, ou0); console.log('  ' + ou0 + ' : ' + Object.keys(vues).length + ' défis joués');
}

/* ───────────── épreuves, à vitesse réelle ───────────── */
function plein(age, sauf) { return { avant: function (o) { if (localStorage.getItem('course-dragons-1')) return; var f = {}; o.ids.forEach(function (k) { f[k] = 3; }); var m = {}; m[o.age] = { robe: 'azur', faits: f, metres: 100, record: [] }; localStorage.setItem('course-dragons-1', JSON.stringify(m)); }, arg: { age: age, ids: require('../defis.js')[age].map(function (m) { return m.id; }) } }; }
async function entrer(nav, age, i, o) { var p = await ouvrir(nav, Object.assign(plein(age), o || {})); await toucher(p, '.age[data-age="' + age + '"]', 'entrée'); await ile(p, age, i, 'entrée'); await pause(200); return p; }
var EPREUVES = {
  doigts: async function (nav) {
    var p = await entrer(nav, 4, 0), e = await etat(p), n = e.z.pre, b = await p.locator('.zone[data-z="pre"] .jeton').first().boundingBox(), x = b.x + b.width / 2, y = b.y + b.height / 2;
    await p.touchscreen.tap(x, y); await p.touchscreen.tap(x, y); await pause(300);
    e = await etat(p); if (e.z.nid !== 1) souci('double toucher : ' + e.z.nid + ' œufs partis au lieu d’un');
    // deux doigts posés ensemble : un seul œuf bouge ; et le jeu continue ensuite
    p = (await fermer(p, 'double toucher'), await entrer(nav, 4, 9)); // le grand vol, puis une mission simple
    await toucher(p, '#maison', 'deux doigts'); await ile(p, 4, 5, 'deux doigts'); await pause(250);
    var c = await p.context().newCDPSession(p), r = await p.locator('.zone[data-z="x"]').boundingBox(), s = await p.locator('.zone[data-z="y"]').boundingBox();
    function pt(z, id, d) { return { x: z.x + z.width / 2 + (d || 0), y: z.y + z.height / 2, id: id }; }
    await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pt(r, 1), pt(s, 2)] });
    await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [pt(r, 1, 6), pt(s, 2, -6)] });
    await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(350);
    e = await etat(p); if (e.z.nid !== 1) souci('deux doigts : ' + e.z.nid + ' œufs partis au lieu d’un');
    // un geste interrompu par le système : l'œuf revient et reste jouable
    await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pt(r, 1)] }); await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [pt(r, 1, 60)] }); await c.send('Input.dispatchTouchEvent', { type: 'touchCancel', touchPoints: [] }); await pause(300);
    var e2 = await etat(p); if (JSON.stringify(e2.z) !== JSON.stringify(e.z) || await p.locator('.jeton.porte').count()) souci('geste interrompu : l’œuf n’est pas revenu');
    // lâché dans le vide : il revient aussi
    var j = await p.locator('.zone[data-z="y"] .jeton').first().boundingBox(); await p.mouse.move(j.x + 20, j.y + 20); await p.mouse.down(); await p.mouse.move(j.x + 60, j.y - 150, { steps: 4 }); await p.mouse.up(); await pause(300);
    e2 = await etat(p); if (JSON.stringify(e2.z) !== JSON.stringify(e.z)) souci('lâché dans le vide : l’œuf a disparu');
    await mission(p, 'après les doigts', false); await fermer(p, 'deux doigts');
  },
  reponse: async function (nav) {
    var p = await entrer(nav, 7, 'vol'), e, k; await pause(200);   // double toucher sur OK puis sur Continuer
    for (k = 0; k < 12; k++) { e = await etat(p); if (e.pas.t === 'clavier' && e.ip === e.nb - 1) break; await etape(p, e, 'double OK', false); await attendre(p, function (x) { return !x.verrou || x.attend; }, 'double OK', 'bloqué'); if ((await etat(p)).attend) { await toucher(p, '#suite', 'double OK'); await pause(320); } }
    await pause(320);   // la question vient d'arriver : le jeu n'écoute rien pendant 260 ms (garde contre le double toucher), un robot irait plus vite que lui
    e = await etat(p); for (var c of String(e.pas.bon)) await toucher(p, '#clavier [data-t="' + c + '"]', 'double OK');
    var b = await p.locator('#clavier .ok').boundingBox(); await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20); await pause(700);
    var f = await etat(p); if (f.gagnes !== e.gagnes + 1 || !f.attend) souci('double toucher sur OK : ' + JSON.stringify(f));
    b = await p.locator('#suite').boundingBox(); await p.touchscreen.tap(b.x + 20, b.y + 20); await p.touchscreen.tap(b.x + 20, b.y + 20); await pause(400);
    var g = await etat(p); if (g.i !== f.i + 1 || g.gagnes !== f.gagnes) souci('double toucher sur Continuer : ' + JSON.stringify(g));
    // clavier de l'ordinateur
    if (g.pas.t === 'clavier') { await p.keyboard.type(String(g.pas.bon)); await p.keyboard.press('Enter'); await pause(700); if (!(await etat(p)).attend) souci('le clavier de l’ordinateur ne répond pas'); }
    // retour à la carte en plein défi : pas de minuterie fantôme
    await toucher(p, '#maison', 'retour'); await pause(3000); if ((await etat(p)).ecran !== 'carte') souci('minuterie fantôme après le retour à la carte');
    await toucher(p, '#son', 'son'); await p.reload(); await pause(200); if (await p.locator('#son').getAttribute('aria-pressed') !== 'true') souci('son coupé non gardé');
    if (await p.locator('#retour').getAttribute('href') !== '../jeux/') souci('lien retour changé'); await fermer(p, 'réponses');
  },
  droite: async function (nav) {   // glisser le dragon sur la droite, trembler, dépasser les bouts ; tourner l'écran en plein défi
    var p = await entrer(nav, 7, 'reculer'), e = await etat(p), r = await p.locator('.regle').boundingBox();
    await p.mouse.move(r.x + r.width * 0.6, r.y + r.height * 0.6); await p.mouse.down(); await p.mouse.move(r.x - 80, r.y + 20, { steps: 6 }); await p.mouse.up();
    e = await etat(p); if (e.position !== 3) souci('droite : le dragon devrait buter à 3, il est à ' + e.position);
    await p.setViewportSize({ width: 820, height: 1180 }); await pause(400); await inspecter(p, 'écran tourné 820×1180');
    await p.setViewportSize({ width: 844, height: 390 }); await pause(400); await inspecter(p, 'écran tourné 844×390'); await mission(p, 'écran tourné 844×390', false); await fermer(p, 'droite');
  },
  abime: async function (nav) {
    var l = ['{', 'null', '[]', '42', '"x"', '{"4":null,"7":7}', '{"4":{"robe":"toString","faits":[1],"metres":"NaN","record":{"a":1}}}', '{"7":{"robe":"braise","faits":{"dix":"abc","zzz":1},"metres":-5,"record":[1,2,"x"]},"son":0}', '{"4":{"robe":"azur","faits":{"compter":1e99,"coup":{}},"record":[9,8,7,6,5,4,3,2]}}'];
    await Promise.all(l.map(async function (v) {
      var ou = 'sauvegarde abîmée ' + v.slice(0, 40), p = await ouvrir(nav, { vite: true, avant: function (v) { if (!sessionStorage.getItem('pose')) { localStorage.setItem('course-dragons-1', v); sessionStorage.setItem('pose', '1'); } }, arg: v });
      try { await toucher(p, '.age[data-age="4"]', ou); await pause(120); if ((await etat(p)).ecran === 'oeufs') { await toucher(p, '.couve', ou); await toucher(p, '#versCarte1', ou); } await toucher(p, '.tuile[data-i="0"]', ou); await mission(p, ou, false); await toucher(p, '#versCarte2', ou); await toucher(p, '#maison', ou); await toucher(p, '.age[data-age="7"]', ou); await pause(120); if ((await etat(p)).ecran === 'accueil') souci(ou + ' : on ne peut pas entrer à 7 ans'); } catch (e) { souci(ou + ' : ' + e.message); }
      await fermer(p, ou);
    }));
  },
  prive: async function (nav) {
    var cas = [['stockage interdit', { avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } }],
      ['sans voix ni son', { avant: function () { Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.AudioContext = undefined; window.webkitAudioContext = undefined; } }],
      ['voix qui plante', { avant: function () { window.SpeechSynthesisUtterance = function () { throw new Error('non'); }; } }],
      ['sans paquet.js', { sansPaquet: true }], ['mouvement réduit', { calme: true }]];
    await Promise.all(cas.map(async function (c) {
      var ou = c[0], p = await ouvrir(nav, Object.assign({ vite: ou !== 'mouvement réduit' }, c[1]));
      try {
        await toucher(p, '.age[data-age="4"]', ou); await toucher(p, '.couve', ou); await toucher(p, '#versCarte1', ou); await toucher(p, '.tuile[data-i="0"]', ou); await mission(p, ou, true);
        if (ou === 'sans paquet.js' && await p.locator('#paquet').isVisible()) souci(ou + ' : lien vers un paquet absent');
        if (ou === 'mouvement réduit') { var n = await p.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).length; }); if (n) souci(ou + ' : ' + n + ' animations'); }
        await toucher(p, '#encore', ou); await pause(200); if ((await etat(p)).ecran !== 'jeu') souci(ou + ' : mission suivante non lancée');
      } catch (e) { souci(ou + ' : ' + e.message); }
      p.erreurs = p.erreurs.filter(function (x) { return ou !== 'sans paquet.js' || !/Failed to load/.test(x); }); await fermer(p, ou);
    }));
  },
  repos: async function (nav) {   // quand rien ne bouge, plus rien ne tourne : ni animation, ni image demandée
    var p = await entrer(nav, 4, 0, null); await pause(2600);
    var r = await p.evaluate(function () { return new Promise(function (ok) { var n = 0, vrai = window.requestAnimationFrame; window.requestAnimationFrame = function (f) { n++; return vrai.call(window, f); }; setTimeout(function () { ok({ n: n, a: document.getAnimations().filter(function (x) { return x.playState === 'running'; }).length }); }, 1000); }); });
    if (r.n || r.a) souci('au repos : ' + r.a + ' animations et ' + r.n + ' images demandées en une seconde'); await fermer(p, 'repos');
  }
};

(async function () {
  var nav = await require('playwright').chromium.launch(), t0 = Date.now(), taches = [];
  if (dossier) fs.mkdirSync(dossier, { recursive: true });
  if (!a('epreuves')) TAILLES.forEach(function (t) { AGES.forEach(function (g) { taches.push(function () { return parcours(nav, t[0], t[1], g); }); }); });
  if (!a('parcours')) Object.keys(EPREUVES).forEach(function (k) { taches.push(async function () { try { await EPREUVES[k](nav); } catch (e) { souci('épreuve ' + k + ' : ' + e.message); } console.log('  épreuve ' + k + ' faite'); }); });
  await Promise.all([0, 1, 2, 3].map(async function () { while (taches.length) await taches.shift()(); }));
  await nav.close();
  if (Object.keys(petits).length) console.log('Plus petit œuf affiché, en px : ' + JSON.stringify(petits));
  console.log((soucis.length ? soucis.length + ' anomalie(s).' : 'Aucune anomalie.') + ' (' + Math.round((Date.now() - t0) / 1000) + ' s)'); process.exit(soucis.length ? 1 : 0);
})();
