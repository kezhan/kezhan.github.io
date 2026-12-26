#!/usr/bin/env node
// node outils/jouer.js [--captures dossier] [--seul voyage] [--age 4] [--taille 390x844d,1366x768] [--graine 3] [--sans-police] [--clavier | --calme | --pannes]
// Joue vraiment au jeu dans Chromium (Playwright) : tous les voyages, aux deux âges, de la première à la dernière manche,
// au doigt et à la souris, aux quatre tailles d'écran (390x844, 844x390, 1024x768 au doigt, 1366x768 à la souris), ou au clavier.
// À chaque manche : une erreur volontaire d'abord, puis la bonne réponse (donnée par le jeu : Metro.solution()).
// Et à chaque étape : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, aucun texte coupé.
// --pannes : mémoire abîmée, pas de paquet.js, moins de mouvement, écran qui tourne en cours de partie, doigt qui glisse.
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), SEUL = option('seul'), AGE = option('age'), CLAVIER = !!option('clavier'), CALME = !!option('calme'), PANNES = !!option('pannes'), GRAINE = option('graine') || '1';
var TAILLES = [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false]];
if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
if (CLAVIER && !option('taille')) TAILLES = [[1366, 768, false]];
if (CALME && !option('taille')) TAILLES = [[1024, 768, true]];
var MIN = 44, SANS_POLICE = !!option('sans-police'), polices = { avec: 0, sans: 0 };

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; quoi = String(quoi).slice(0, 500); if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function dit(s) { console.log(s); }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png' };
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

// o : { taille, calme, sansPaquet, memo, requete }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || [1024, 768, false];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: o.dpr || 1, hasTouch: !!t[2], reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('erreur : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load resource/.test(m.text())) erreurs.push('console : ' + m.text()); });
  if (SANS_POLICE) await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  if (o.sansPaquet) await page.route(/paquet\.js/, function (r) { r.abort(); });
  if (o.memo !== undefined) await page.addInitScript(function (m) { try { if (!sessionStorage.getItem('pose')) { localStorage.setItem('metro-v1', m); sessionStorage.setItem('pose', '1'); } } catch (e) { /* rien */ } }, o.memo);
  await page.goto(base + '/jeu-metro/index.html?presse&graine=' + GRAINE + (o.requete || ''));
  await page.waitForFunction(function () { return window.Metro && window.Metro.jeu; });
  // la vraie police (Baloo 2), si le réseau la donne : les largeurs de texte contrôlées sont alors celles que verra l'enfant
  if (!SANS_POLICE) { try { await page.waitForFunction(function () { return document.fonts.check('800 20px "Baloo 2"') && document.fonts.check('500 20px "Baloo 2"'); }, null, { timeout: 4000 }); polices.avec++; } catch (e) { polices.sans++; } }
  return { ctx: ctx, page: page, erreurs: erreurs, doigt: !!t[2], taille: t };
}

// ce qu'on contrôle à chaque étape, dans la page
function controle(MIN) {
  var W = innerWidth, H = innerHeight, pb = [], ecran = document.body.dataset.ecran, sec = document.getElementById(ecran);
  function vis(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && s.display !== 'none' && +s.opacity > 0.05; }
  function nom(e) { return (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.getAttribute('class') ? '.' + String(e.getAttribute('class')).split(' ').join('.') : '')) + (e.dataset && e.dataset.s ? '[s=' + e.dataset.s + ']' : '') + ' « ' + (e.textContent || e.getAttribute('aria-label') || '').trim().slice(0, 30) + ' »'; }
  var de = document.documentElement;
  if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) pb.push('la page déborde : ' + de.scrollWidth + 'x' + de.scrollHeight);
  // les cibles : assez grandes, dans l'écran
  [].slice.call(document.querySelectorAll('#barre a, #barre button, main button, main a, main [role="button"]')).forEach(function (e) {
    if (!vis(e) || e.disabled) return;
    var z = e.querySelector && e.querySelector('.zone') || e, r = z.getBoundingClientRect();
    if (r.width < MIN - 0.6 || r.height < MIN - 0.6) pb.push('cible trop petite ' + Math.round(r.width) + 'x' + Math.round(r.height) + ' : ' + nom(e));
    var cx = r.left + r.width / 2, cy = r.top + r.height / 2;
    if (cx < 0 || cy < 0 || cx > W || cy > H) pb.push('cible hors écran : ' + nom(e));
    else if (!e.closest('svg') && (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1)) pb.push('cible qui dépasse de l’écran : ' + nom(e));
  });
  // les textes : jamais coupés, jamais hors de l'écran
  [].slice.call(sec.querySelectorAll('*')).concat([].slice.call(document.querySelectorAll('#barre *'))).forEach(function (e) {
    if (!vis(e)) return;
    var aTexte = [].some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.textContent.trim(); });
    if (!aTexte) return;
    var r = e.getBoundingClientRect();
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('texte hors écran : ' + nom(e) + ' ' + [Math.round(r.left), Math.round(r.top), Math.round(r.right), Math.round(r.bottom)].join(','));
    if (!(e instanceof SVGElement) && e.clientWidth > 0 && (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + 2) && getComputedStyle(e).overflow !== 'visible') pb.push('texte coupé : ' + nom(e));
    if (!(e instanceof SVGElement)) { var p = e.parentElement, q = p && p.getBoundingClientRect(); if (q && p !== sec && getComputedStyle(p).display !== 'contents' && (r.left < q.left - 3 || r.right > q.right + 3) && r.width > 0 && !/svg/i.test(p.tagName)) pb.push('texte qui sort de sa boîte : ' + nom(e)); }
    if (e instanceof SVGElement) { var sv = e.ownerSVGElement.getBoundingClientRect(); if (r.left < sv.left - 2 || r.right > sv.right + 2 || r.top < sv.top - 2 || r.bottom > sv.bottom + 2) pb.push('texte hors du dessin : ' + nom(e)); if (r.height < 8.5) pb.push('texte trop petit (' + r.height.toFixed(1) + ' px) : ' + nom(e)); }
  });
  if (ecran === 'jeu') {
    var blocs = ['consigne', 'scene', 'bas'].map(function (id) { return document.getElementById(id); }).filter(vis).map(function (e) { return { id: e.id, r: e.getBoundingClientRect() }; });
    blocs.forEach(function (a, i) {
      if (a.r.left < -1 || a.r.top < -1 || a.r.right > W + 1 || a.r.bottom > H + 1) pb.push('#' + a.id + ' sort de l’écran');
      blocs.slice(i + 1).forEach(function (b) { if (a.r.left < b.r.right - 2 && b.r.left < a.r.right - 2 && a.r.top < b.r.bottom - 2 && b.r.top < a.r.bottom - 2) pb.push('#' + a.id + ' et #' + b.id + ' se chevauchent'); });
      [].slice.call(document.getElementById(a.id).children).forEach(function (c) { if (!vis(c) || /\b(part|non)\b/.test(c.className)) return; var r = c.getBoundingClientRect(); if (r.left < a.r.left - 3 || r.right > a.r.right + 3 || r.top < a.r.top - 3 || r.bottom > a.r.bottom + 3) pb.push(nom(c) + ' déborde de #' + a.id + ' (' + Math.round(r.width) + 'x' + Math.round(r.height) + ' dans ' + Math.round(a.r.width) + 'x' + Math.round(a.r.height) + ')'); });
    });
    var sc = document.getElementById('scene').getBoundingClientRect();
    if (vis(document.getElementById('scene')) && (sc.height < 90 || sc.width < 150)) pb.push('scène trop petite : ' + Math.round(sc.width) + 'x' + Math.round(sc.height));
    var barre = document.getElementById('barre').getBoundingClientRect(), co = document.getElementById('consigne').getBoundingClientRect();
    if (co.top < barre.bottom - 2) pb.push('la consigne passe sous la barre');
  }
  return pb;
}

async function verifier(S, ou) {
  var pb = await S.page.evaluate(controle, MIN);
  pb.forEach(function (p) { ok(false, ou + ' : ' + p); });
  if (!pb.length) faits++;
  while (S.erreurs.length) ok(false, ou + ' : ' + S.erreurs.shift());
}

// agir sur un élément : au doigt, à la souris ou au clavier
async function agir(S, sel, ou) {
  var p = await S.page.evaluate(function (sel) {
    var e = document.querySelector(sel); if (!e) return null;
    var z = e.querySelector('.zone') || e, r = z.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, v = document.elementFromPoint(x, y);
    return { x: x, y: y, dessus: !!v && (e.contains(v) || v === e), inactif: !!e.disabled, qui: v ? (v.id || v.tagName + '.' + v.getAttribute('class')) : '' };
  }, sel);
  if (!ok(!!p, ou + ' : introuvable ' + sel)) return false;
  if (!ok(!p.inactif, ou + ' : bouton inactif ' + sel)) return false;
  if (CLAVIER) { await S.page.evaluate(function (sel) { document.querySelector(sel).focus(); }, sel); await S.page.keyboard.press('Enter'); return true; }
  ok(p.dessus, ou + ' : ' + sel + ' est recouvert par ' + p.qui);
  if (S.doigt) await S.page.touchscreen.tap(p.x, p.y); else await S.page.mouse.click(p.x, p.y);
  return true;
}
function etat(S) { return S.page.evaluate(function () { var j = window.Metro.jeu; return { ecran: document.body.dataset.ecran, gagnee: j.gagnee, bloque: j.bloque, i: j.i, t: j.d && j.d.t, aide: document.getElementById('texte').className === 'aide', erreurs: j.erreurs, tour: j.S && j.S.sim ? j.S.sim.t : -1 }; }); }
async function libre(S) { for (var k = 0; k < 80; k++) { var e = await etat(S); if (!e.bloque) return e; await pause(60); } return etat(S); }

async function jouerManche(S, ou) {
  var fautFaux = true, fautDetour = true, garde = 0, e = await libre(S), cap = false;
  await verifier(S, ou + ' (début)');
  if (CAPTURES) await S.page.screenshot({ path: path.join(CAPTURES, ou.replace(/[^a-z0-9]+/gi, '_') + '.png') });
  while (!e.gagnee && garde++ < 260) {
    var sol = await S.page.evaluate(function () { return window.Metro.solution(); });
    if (!ok(!!sol && Array.isArray(sol.bon), ou + ' : pas de solution')) return false;
    if (fautFaux && sol.faux) {
      fautFaux = false;
      for (var a = 0; a < sol.faux.length; a++) await agir(S, sol.faux[a], ou + ' (erreur voulue)');
      await pause(40); e = await etat(S);
      ok(e.aide && !e.gagnee, ou + ' : l’erreur voulue n’a pas été signalée');
      await verifier(S, ou + ' (après l’erreur)');
      if (CAPTURES && !cap) { cap = true; await S.page.screenshot({ path: path.join(CAPTURES, ou.replace(/[^a-z0-9]+/gi, '_') + '_err.png') }); }
      e = await libre(S); continue;
    }
    if (fautDetour && sol.detour) {
      fautDetour = false; var av = e.erreurs;
      for (var b = 0; b < sol.detour.length; b++) { await agir(S, sol.detour[b], ou + ' (mauvais trajet)'); await pause(20); }
      e = await etat(S);
      ok(!e.gagnee && e.erreurs === av + 1, ou + ' : un trajet moins bon que le meilleur a été accepté');
      await verifier(S, ou + ' (trajet refusé)');
      await pause(300); e = await libre(S); continue;
    }
    for (var c = 0; c < sol.bon.length; c++) { if (!await agir(S, sol.bon[c], ou)) return false; await pause(15); }
    if (sol.regul) { for (var w = 0; w < 60; w++) { e = await etat(S); if (e.gagnee || e.tour !== sol.t) break; await pause(40); } if (garde % 6 === 1) await verifier(S, ou + ' (en route)'); }
    else if (sol.attendre) await pause(60);
    e = await libre(S);
  }
  if (!ok(e.gagnee, ou + ' : manche non gagnée après ' + garde + ' gestes')) return false;
  await pause(60);
  await verifier(S, ou + ' (gagné)');
  if (CAPTURES) await S.page.screenshot({ path: path.join(CAPTURES, ou.replace(/[^a-z0-9]+/gi, '_') + '_ok.png') });
  return true;
}

async function jouerVoyage(S, age, k, ou) {
  await agir(S, '.mission[data-i="' + k + '"]', ou);
  await pause(60);
  var n = await S.page.evaluate(function () { return window.Metro.jeu.m.manches.length; });
  for (var i = 0; i < n; i++) {
    var e = await etat(S);
    if (!ok(e.ecran === 'jeu' && e.i === i, ou + ' : manche ' + (i + 1) + ' attendue, écran ' + e.ecran + ' manche ' + (e.i + 1))) return false;
    if (!await jouerManche(S, ou + ' m' + (i + 1) + ' ' + e.t)) return false;
    await agir(S, '#suite', ou + ' suite'); await pause(80);
  }
  var f = await etat(S);
  if (!ok(f.ecran === 'fete', ou + ' : pas de fête à la fin')) return false;
  await pause(120);
  await verifier(S, ou + ' (fête)');
  if (CAPTURES) await S.page.screenshot({ path: path.join(CAPTURES, ou.replace(/[^a-z0-9]+/gi, '_') + '_fete.png') });
  return true;
}

async function partie(nav, base, taille, age, o) {
  var sept = { fait: { 4: [], 7: require('../donnees.js').MISSIONS[7].map(function (m) { return m.id; }) } };      // la série difficile s'ouvre quand la précédente est finie
  var S = await ouvrir(nav, base, Object.assign({ taille: taille, requete: '&tout', memo: age === 9 ? JSON.stringify(sept) : undefined }, o || {})), nom = taille[0] + 'x' + taille[1] + (taille[2] ? ' doigt' : CLAVIER ? ' clavier' : ' souris') + ' ' + age + ' ans';
  await verifier(S, nom + ' accueil');
  if (CAPTURES) await S.page.screenshot({ path: path.join(CAPTURES, (taille[0] + 'x' + taille[1]) + '_accueil.png') });
  await agir(S, '#age' + Math.min(age, 7), nom); await pause(80);
  if (age === 9) { await agir(S, '#plusDifficile', nom); await pause(80); ok(await S.page.evaluate(function () { return document.body.dataset.serie === '9'; }), nom + ' : série difficile'); }
  await verifier(S, nom + ' voyages');
  if (CAPTURES) await S.page.screenshot({ path: path.join(CAPTURES, (taille[0] + 'x' + taille[1]) + '_' + age + '_voyages.png') });
  var ids = await S.page.evaluate(function (a) { return window.Metro.MISSIONS[a].map(function (m) { return m.id; }); }, age), reussis = 0;
  for (var k = 0; k < ids.length; k++) {
    if (SEUL && ids[k] !== SEUL) continue;
    var bon = await jouerVoyage(S, age, k, taille[0] + 'x' + taille[1] + ' ' + age + ' ' + ids[k]);
    if (bon) reussis++;
    var e = await etat(S);
    if (e.ecran === 'fete') await agir(S, '#versReseau', nom + ' retour'); else await S.page.keyboard.press('Escape');
    await pause(80);
  }
  await verifier(S, nom + ' voyages (fin)');
  if (!SEUL) {
    var m = await S.page.evaluate(function (a) { var m = JSON.parse(localStorage.getItem('metro-v1') || '{}'), c = JSON.parse(localStorage.getItem('cartes-album-' + Math.min(a, 7)) || '{}'); return { fait: (m.fait && m.fait[a] || []).length, paquets: c.paquets || 0 }; }, age);
    ok(m.fait === ids.length, nom + ' : ' + m.fait + ' voyages retenus sur ' + ids.length);
    ok(m.paquets === Math.floor(ids.length / 3), nom + ' : ' + m.paquets + ' paquets de cartes reçus, attendu ' + Math.floor(ids.length / 3));
  }
  dit('  ' + nom + ' : ' + reussis + ' voyages joués jusqu’au bout');
  await S.ctx.close();
}

async function pannes(nav, base) {
  dit('Pannes et cas particuliers');
  // mémoire abîmée
  var mauvais = ['{', '[]', '"x"', '{"fait":{"4":"oui","7":[1,2,{}]},"etoiles":7,"paquets":[]}', '{"fait":{"4":["transports","transports","inconnu"]},"etoiles":{"4":{"transports":99}}}'];
  for (var i = 0; i < mauvais.length; i++) {
    var S = await ouvrir(nav, base, { memo: mauvais[i] });
    await agir(S, '#age4', 'mémoire abîmée ' + i); await pause(60);
    await verifier(S, 'mémoire abîmée ' + i);
    ok(await S.page.evaluate(function () { return document.querySelectorAll('.mission').length === 8; }), 'mémoire abîmée ' + i + ' : les voyages s’affichent');
    await S.ctx.close();
  }
  // sans paquet.js : le jeu marche, pas de lien vers un paquet
  S = await ouvrir(nav, base, { sansPaquet: true });
  await agir(S, '#age4', 'sans paquet'); await pause(60);
  for (i = 0; i < 3; i++) { await jouerVoyage(S, 4, i, 'sans paquet ' + i); if (i < 2) { await agir(S, '#versReseau', 'sans paquet'); await pause(60); } }
  ok(await S.page.evaluate(function () { return !!document.querySelector('.cadeau') && !document.querySelector('.cadeau a'); }), 'sans paquet.js : la fête félicite sans proposer de paquet');
  await S.ctx.close();
  // la progression : sans ?tout, le deuxième voyage ne s'ouvre qu'après le premier
  S = await ouvrir(nav, base, {});
  await agir(S, '#age7', 'progression'); await pause(60);
  ok(await S.page.evaluate(function () { var m = document.querySelectorAll('.mission'); return !m[0].disabled && m[1].disabled && m[10].disabled; }), 'progression : seul le premier voyage est ouvert');
  await jouerVoyage(S, 7, 0, 'progression 7 plan');
  await agir(S, '#versReseau', 'progression'); await pause(60);
  ok(await S.page.evaluate(function () { var m = document.querySelectorAll('.mission'); return !m[1].disabled && m[2].disabled; }), 'progression : le deuxième voyage s’ouvre');
  await S.page.reload(); await S.page.waitForFunction(function () { return window.Metro && window.Metro.jeu; });
  ok(await S.page.evaluate(function () { return document.querySelector('#age7 .ou').textContent.trim() === '1 / 11'; }), 'progression : retenue après rechargement');
  await S.ctx.close();
  // l'écran tourne en cours de partie : le plan se recouche sans erreur
  S = await ouvrir(nav, base, { taille: [390, 844, true], requete: '&tout' });
  await agir(S, '#age7', 'rotation'); await pause(60);
  var tours = [[1, 'corr1'], [9, 'batir'], [10, 'regul'], [6, 'duree']];
  for (i = 0; i < tours.length; i++) {
    await agir(S, '.mission[data-i="' + tours[i][0] + '"]', 'rotation'); await pause(80);
    await S.page.setViewportSize({ width: 844, height: 390 }); await pause(260);
    await verifier(S, 'rotation ' + tours[i][1] + ' paysage');
    await S.page.setViewportSize({ width: 390, height: 844 }); await pause(260);
    await verifier(S, 'rotation ' + tours[i][1] + ' portrait');
    await jouerManche(S, 'rotation ' + tours[i][1]);
    await S.page.keyboard.press('Escape'); await pause(60);
  }
  await S.ctx.close();
  // suivre la ligne en glissant (souris appuyée), sans lever le doigt
  S = await ouvrir(nav, base, { taille: [1366, 768, false], requete: '&tout' });
  await agir(S, '#age4', 'glisser'); await pause(60);
  await agir(S, '.mission[data-i="1"]', 'glisser'); await pause(100);
  var pts = await S.page.evaluate(function () { var d = window.Metro.jeu.d; return [0, 1, 2, 3, 4].map(function (c) { var r = document.querySelector('.arret[data-l="' + d.cible + '"][data-c="' + c + '"] .zone').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }); });
  await S.page.mouse.move(pts[0][0], pts[0][1]); await S.page.mouse.down();
  for (i = 1; i < 5; i++) { await S.page.mouse.move(pts[i][0], pts[i][1], { steps: 8 }); await pause(30); }
  await S.page.mouse.up(); await pause(60);
  ok((await etat(S)).gagnee, 'glisser : la ligne suivie d’un seul geste est gagnée');
  await verifier(S, 'glisser');
  // couper le son : retenu
  await agir(S, '#son', 'son'); await pause(40);
  ok(await S.page.evaluate(function () { return JSON.parse(localStorage.getItem('metro-v1')).muet === true && document.getElementById('son').getAttribute('aria-pressed') === 'true'; }), 'son : coupé et retenu');
  await S.ctx.close();
}

(async function () {
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port, nav = await chromium.launch();
  try {
    if (PANNES) await pannes(nav, base);
    else {
      for (var t = 0; t < TAILLES.length; t++) {
        var ages = AGE ? [+AGE] : [4, 7, 9];
        for (var a = 0; a < ages.length; a++) await partie(nav, base, TAILLES[t], ages[a], { calme: CALME });
      }
    }
  } catch (e) { ok(false, 'arrêt : ' + (e && e.stack || e)); }
  await nav.close(); srv.close();
  dit('Police Baloo 2 : chargée dans ' + polices.avec + ' page(s), absente dans ' + polices.sans + '.');
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec' + (echecs.length > 1 ? 's' : ''));
  if (echecs.length) { var vus = {}; echecs.forEach(function (x) { var k = x.replace(/\d+x\d+ \d \w+ m\d+ \w+/, '').replace(/\d+/g, 'N'); vus[k] = (vus[k] || 0) + 1; }); dit('Par sorte :'); Object.keys(vus).sort(function (x, y) { return vus[y] - vus[x]; }).slice(0, 40).forEach(function (k) { dit('  ' + vus[k] + ' × ' + k); }); }
  process.exit(echecs.length ? 1 : 0);
})();
