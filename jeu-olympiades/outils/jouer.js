#!/usr/bin/env node
// node outils/jouer.js [--vite] [--captures dossier] [--seul epreuve] [--age 4] [--taille 390x844d,1366x768] [--clavier | --calme | --pannes]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les épreuves, aux deux âges, de la première à la dernière manche,
// au doigt et à la souris, aux quatre tailles d'écran (390x844, 844x390, 1024x768 au doigt, 1366x768 à la souris), puis au clavier.
// À chaque manche : une erreur volontaire d'abord, puis la bonne réponse. Et à chaque étape : aucune erreur JavaScript,
// cibles tactiles >= 44 px, rien hors de l'écran, aucun texte coupé. Puis les pannes (mémoire abîmée, pas de paquet.js,
// moins de mouvement). Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), VITE = !!option('vite'), SEUL = option('seul'), AGE = option('age'), CLAVIER = !!option('clavier');
var TAILLES = VITE ? [[1024, 768, false]] : [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false]];
if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var MIN = 44;

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; quoi = String(quoi).slice(0, 400); if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function dit(s) { console.log(s); }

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
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !(o.sansPaquet && /Failed to load resource/.test(m.text()))) erreurs.push('console.error : ' + m.text()); });
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });      // pas de réseau pendant les essais
  if (o.sansPaquet) await page.route(/paquet\.js/, function (r) { r.abort(); });
  if (o.memo !== undefined) await page.addInitScript(function (m) { if (!sessionStorage.getItem('pose')) { localStorage.setItem('olympiades-v1', m); sessionStorage.setItem('pose', '1'); } }, o.memo);
  await page.goto(base + '/jeu-olympiades/index.html?' + (o.requete === undefined ? 'tout&graine=' + (o.graine || 1) + '&presse' : o.requete));
  page.erreurs = erreurs; page.doigt = !!t[2]; page.nom = t[0] + 'x' + t[1] + (t[2] ? ' doigt' : ' souris') + (o.calme ? ' calme' : '');
  return page;
}
function attendre(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
async function toucher(page, x, y) { if (page.doigt) await page.touchscreen.tap(x, y); else await page.mouse.click(x, y); }
async function centre(page, sel) {
  var b = await page.evaluate(function (s) { var e = document.querySelector(s); if (!e) return null; var r = e.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, sel);
  if (!b) throw new Error('introuvable : ' + sel);
  return b;
}
async function appuyer(page, sel) { var c = await centre(page, sel); await toucher(page, c.x, c.y); }
function etat(page) { return page.evaluate(function () { var j = window.Olympiades.jeu; return { ecran: document.body.dataset.ecran, i: j.i, gagnee: j.gagnee, bloque: j.bloque, erreurs: j.erreurs, t: j.d && j.d.t, classe: document.getElementById('texte').className, texte: document.getElementById('texte').textContent }; }); }
function sol(page) { return page.evaluate(function () { return window.Olympiades.solution(); }); }
async function jusqua(page, f, quoi, ms) {
  var fin = Date.now() + (ms || 8000);
  while (Date.now() < fin) { if (await f()) return true; await attendre(30); }
  ok(false, page.nom + ' : attente trop longue — ' + quoi); return false;
}

/* ───────── le contrôle de la mise en page, dans la page ───────── */
function controleDansLaPage(MIN) {
  var pb = [], W = innerWidth, H = innerHeight, de = document.documentElement;
  function visible(e) { var s = getComputedStyle(e); if (s.visibility === 'hidden' || s.display === 'none' || +s.opacity === 0) return false; var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; }
  function nom(e) { return (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.className && e.className.baseVal === undefined && e.className ? '.' + String(e.className).split(' ')[0] : '')) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 30) + ' »'; }
  if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) pb.push('la page déborde : ' + de.scrollWidth + 'x' + de.scrollHeight);
  var ecran = document.querySelector('main > section:not([hidden])');
  Array.prototype.forEach.call(document.querySelectorAll('button, a, [role="button"]'), function (e) {
    if (!visible(e) || e.closest('[hidden]')) return;
    var r = e.getBoundingClientRect();
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors écran : ' + nom(e) + ' ' + Math.round(r.left) + ',' + Math.round(r.top) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height));
    if (!e.disabled && (r.width < MIN - 0.5 || r.height < MIN - 0.5)) pb.push('cible trop petite : ' + nom(e) + ' ' + Math.round(r.width * 10) / 10 + 'x' + Math.round(r.height * 10) / 10);
  });
  var boites = ecran ? ecran.querySelectorAll('#texte, .mot, .nom, .val, .rang, .option, .bac, .btn, h1, h2, p, li, td, .eq, .carte, .mission, .porte, .quoi, .ou, .cadran, .action, .jauge i') : [];
  Array.prototype.forEach.call(document.querySelectorAll('#titre'), function (e) { if (visible(e) && e.scrollWidth > e.clientWidth + 1) pb.push('titre coupé : ' + nom(e)); });
  Array.prototype.forEach.call(boites, function (e) {
    if (!visible(e) || (e.closest('.prise'))) return;
    var r = e.getBoundingClientRect();
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('texte hors écran : ' + nom(e));
    if (e.scrollWidth > e.clientWidth + 2 || e.scrollHeight > e.clientHeight + 2) pb.push('texte qui déborde de sa boîte : ' + nom(e) + ' ' + e.scrollWidth + 'x' + e.scrollHeight + ' dans ' + e.clientWidth + 'x' + e.clientHeight);
    var g = document.createRange(); g.selectNodeContents(e); var t = g.getBoundingClientRect();
    if (t.width && (t.left < r.left - 2 || t.right > r.right + 2 || t.top < r.top - 3 || t.bottom > r.bottom + 3)) pb.push('texte plus grand que sa boîte : ' + nom(e));
    var p = e.parentElement && e.parentElement.closest('button, .carte, .place, #consigne, .carton, table');
    if (p) { var q = p.getBoundingClientRect(); if (t.width && (t.left < q.left - 2 || t.right > q.right + 2 || t.top < q.top - 2 || t.bottom > q.bottom + 2)) pb.push('texte qui sort de ' + nom(p) + ' : ' + nom(e)); }
  });
  if (document.body.dataset.ecran === 'jeu') {
    var z = ['#consigne', '#scene', '#bas'].map(function (s) { var e = document.querySelector(s); return e && visible(e) ? [s, e.getBoundingClientRect()] : null; }).filter(Boolean);
    z.forEach(function (a, i) {
      if (a[1].bottom > H + 1 || a[1].right > W + 1) pb.push(a[0] + ' sort de l’écran');
      if (a[0] === '#scene' && (a[1].width < 120 || a[1].height < 90)) pb.push('scène trop petite : ' + Math.round(a[1].width) + 'x' + Math.round(a[1].height));
      z.slice(i + 1).forEach(function (b) { var ox = Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left), oy = Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top); if (ox > 2 && oy > 2) pb.push(a[0] + ' chevauche ' + b[0]); });
    });
    var barre = document.getElementById('barre').getBoundingClientRect(), c = document.getElementById('consigne').getBoundingClientRect();
    if (c.top < barre.bottom - 2) pb.push('la consigne passe sous la barre');
    ['#scene', '#bas'].forEach(function (s) { var p = document.querySelector(s); if (!p || !visible(p)) return; var pr = p.getBoundingClientRect(); Array.prototype.forEach.call(p.querySelectorAll(':scope > *, :scope > * > button, :scope > * > *'), function (e) { if (!visible(e)) return; var r = e.getBoundingClientRect(); if (r.left < pr.left - 3 || r.right > pr.right + 3 || r.top < pr.top - 3 || r.bottom > pr.bottom + 8) pb.push(nom(e) + ' sort de ' + s + ' (' + Math.round(r.width) + 'x' + Math.round(r.height) + ' dans ' + Math.round(pr.width) + 'x' + Math.round(pr.height) + ')'); }); });
    // un dessin doit avoir de la place
    Array.prototype.forEach.call(document.querySelectorAll('#scene .vue, #scene .ecran, #scene .coeur, .option .dessin, .carte .dessin, .bac .dessin'), function (e) { if (!visible(e) || e.closest('.prise')) return; var r = e.getBoundingClientRect(); if (r.width < 34 || r.height < 34) pb.push('dessin écrasé : ' + nom(e) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height)); });
  }
  if (document.body.dataset.ecran === 'fete') { var k = document.querySelector('.carton'); if (k && (k.scrollHeight > k.clientHeight + 2)) pb.push('le carton de la fête déborde : ' + k.scrollHeight + ' px pour ' + k.clientHeight + (k.classList.contains('garni') ? ', avec un paquet' : '') + (k.querySelector('.promu') ? ', avec un grade' : '')); }
  if (document.body.dataset.ecran === 'stade') { var g2 = document.querySelector('#epreuves'); if (g2.scrollHeight > g2.clientHeight + 2) pb.push('la liste des épreuves déborde'); Array.prototype.forEach.call(document.querySelectorAll('.mission .image'), function (e) { var r = e.getBoundingClientRect(); if (r.height < 34) pb.push('image d’épreuve écrasée ' + Math.round(r.height)); }); }
  return pb;
}
var vues = 0;
async function controle(page, ou) {
  for (var tourA = 0; tourA < 6; tourA++) {
  var encore = await page.evaluate(function () { return Promise.all(document.getAnimations().filter(function (a) { return a.effect && a.effect.getComputedTiming().iterations !== Infinity && a.effect.getComputedTiming().duration < 2000; }).map(function (a) { return a.finished.catch(function () {}); }).concat([new Promise(function (r) { setTimeout(r, 30); })])).then(function () { return document.getAnimations().some(function (a) { var t = a.effect && a.effect.getComputedTiming(); return t && t.iterations !== Infinity && t.duration < 2000 && a.playState === 'running'; }); }); });
  if (!encore) break; }
  var pb = await page.evaluate(controleDansLaPage, MIN);
  ok(pb.length === 0, page.nom + ' — ' + ou + ' : ' + pb.slice(0, 4).join(' | '));
  ok(page.erreurs.length === 0, page.nom + ' — ' + ou + ' : ' + page.erreurs.join(' | ')); page.erreurs.length = 0;
  if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); await page.screenshot({ path: path.join(CAPTURES, page.nom.replace(/ /g, '-') + '_' + String(++vues).padStart(3, '0') + '_' + ou.replace(/[^a-z0-9]+/gi, '-').slice(0, 50) + '.png') }); }
}

/* ───────── jouer une manche : une erreur exprès, puis juste ───────── */
async function jouerManche(page, ou, clavier) {
  var e = await etat(page), s = await sol(page), avant = e.erreurs, k;
  async function touche(sel) { if (clavier) { await page.evaluate(function (q) { document.querySelector(q).focus(); }, sel); await page.keyboard.press('Enter'); } else await appuyer(page, sel); }
  async function action() { if (clavier) await page.keyboard.press(' '); else await appuyer(page, '.action'); }
  async function fauteAttendue(quoi) {
    await jusqua(page, async function () { return (await etat(page)).erreurs > avant; }, ou + ' : l’erreur volontaire (' + quoi + ') doit être comptée', 5000);
    var x = await etat(page); ok(x.erreurs === avant + 1 && x.classe === 'aide' && !x.gagnee, page.nom + ' — ' + ou + ' : l’erreur volontaire (' + quoi + ') doit être signalée, sans rien casser (' + x.erreurs + '/' + (avant + 1) + ' ' + x.classe + ')'); avant = x.erreurs; await controle(page, ou + ' erreur');
  }
  async function quand(cle, quoi) { return jusqua(page, async function () { return (await sol(page))[cle]; }, ou + ' : ' + quoi, 15000); }
  if (s.sorte === 'choix') {
    if (s.faux.length) { await touche('.option[data-k="' + s.faux[0] + '"]'); await fauteAttendue('mauvaise réponse'); }
    await touche('.option[data-k="' + s.bon[0] + '"]');
  } else if (s.sorte === 'tri') {
    for (k = 0; k < 20; k++) {
      await jusqua(page, async function () { var x = await etat(page); return !x.bloque || x.gagnee; }, ou + ' carte suivante');
      if ((await etat(page)).gagnee) break;
      s = await sol(page);
      if (k === 0) { await touche('.bac[data-b="' + s.faux[0] + '"]'); await fauteAttendue('mauvaise case'); }
      if (k === 1) await controle(page, ou + ' carte 2');
      await touche('.bac[data-b="' + s.bon + '"]');
    }
  } else if (s.sorte === 'ordre') {
    var faux = s.bon.slice(1).concat(s.bon[0]);
    for (k = 0; k < faux.length; k++) { await touche('.pioche .carte[data-id="' + faux[k] + '"]'); if (k === 1) await controle(page, ou + ' en cours'); }
    await fauteAttendue('mauvais ordre');
    // on se ravise : poser une carte, la reprendre
    s = await sol(page);
    for (k = 0; k < s.bon.length; k++) {
      var x = await sol(page), p = x.pose.indexOf(null); if (p < 0) break;
      await touche('.pioche .carte[data-id="' + x.bon[p] + '"]');
    }
  } else if (s.sorte === 'suite') {
    await jusqua(page, async function () { return (await sol(page)).pret; }, ou + ' : la démonstration');
    await controle(page, ou + ' à toi');
    var autre = ['gSaut', 'gAiles', 'gChat', 'gOurs'].filter(function (g) { return g !== s.gestes[0]; })[0];
    await touche('.geste[data-g="' + autre + '"]'); await fauteAttendue('mauvais geste');
    await jusqua(page, async function () { return (await sol(page)).pret; }, ou + ' : la démonstration rejouée');
    for (k = 0; k < s.gestes.length; k++) await touche('.geste[data-g="' + s.gestes[k] + '"]');
  } else if (s.sorte === 'pouls') {
    await jusqua(page, async function () { return (await sol(page)).pret; }, ou + ' : les battements');
    await touche('.option[data-v="' + s.faux + '"]'); await fauteAttendue('mauvais compte');
    await touche('#revoir');
    await jusqua(page, async function () { return (await sol(page)).pret; }, ou + ' : les battements réécoutés');
    await touche('.option[data-v="' + s.bon + '"]');
  } else if (s.sorte === 'adresse') {
    await quand('mauvais', 'le mauvais moment'); await action(); await fauteAttendue('mauvais moment');
    for (k = 0; k < 6; k++) {
      await quand('bon', 'le bon moment'); await action();
      var gagne = false, fin = Date.now() + 2500;
      while (Date.now() < fin) { var y = await etat(page); if (y.gagnee) { gagne = true; break; } if (y.erreurs > avant) { avant = y.erreurs; break; } await attendre(40); }
      if (gagne) break;
    }
    ok(k < 3, page.nom + ' — ' + ou + ' : l’épreuve d’adresse doit se réussir en appuyant au bon moment (essais : ' + (k + 1) + ')');
  } else if (s.sorte === 'sprint') {
    if (s.mode === 'lent') {
      await action(); await attendre(60); await action(); await attendre(60); await action(); await fauteAttendue('trop vite sur la poutre');
      for (k = 0; k < 30 && !(await etat(page)).gagnee; k++) { await attendre(470); await action(); }
    } else { for (k = 0; k < 40 && !(await etat(page)).gagnee; k++) { await action(); if (k === 3) await controle(page, ou + ' en course'); } }
  } else if (s.sorte === 'parcours') {
    if (clavier) { await page.evaluate(function (r) { document.querySelector('.pastille[data-r="' + r + '"]').focus(); }, s.faux[0]); await page.keyboard.press('Enter'); } else await appuyer(page, '.pastille[data-r="' + s.faux[0] + '"]');
    await fauteAttendue('mauvais chemin');
    if (clavier) { await page.evaluate(function (r) { document.querySelector('.pastille[data-r="' + r + '"]').focus(); }, s.bon); await page.keyboard.press(' '); } else await appuyer(page, '.pastille[data-r="' + s.bon + '"]');
  } else if (s.sorte === 'lacets') {
    await appuyer(page, '.oeillet[data-k="' + s.faux + '"]'); await fauteAttendue('mauvais trou');
    for (k = 0; k < 7; k++) {
      if (clavier) { await page.evaluate(function (j) { document.querySelector('.oeillet[data-k="' + j + '"]').focus(); }, k); await page.keyboard.press('Enter'); } else await appuyer(page, '.oeillet[data-k="' + k + '"]');
      if (k === 3) await controle(page, ou + ' en cours');
    }
  } else ok(false, ou + ' : sorte inconnue ' + JSON.stringify(s));
  await jusqua(page, async function () { return (await etat(page)).gagnee; }, ou + ' : la manche doit se gagner', 9000);
  await controle(page, ou + ' gagnée');
}

async function jouerMission(page, age, i, clavier) {
  var info = await page.evaluate(function (a) { return window.Olympiades.MISSIONS[a[0]][a[1]]; }, [age, i]), ou0 = age + ' ans ' + info.id, m;
  await appuyer(page, '.mission[data-i="' + i + '"]');
  for (m = 0; m < info.manches.length; m++) {
    var ou = ou0 + ' ' + (m + 1);
    await jusqua(page, async function () { var e = await etat(page); return e.ecran === 'jeu' && e.i === m && !e.gagnee; }, ou + ' : la manche doit s’ouvrir');
    await controle(page, ou);
    await jouerManche(page, ou, clavier);
    if (clavier) await page.keyboard.press('Enter'); else await appuyer(page, '#suite');
  }
  await jusqua(page, async function () { return (await etat(page)).ecran === 'fete'; }, ou0 + ' : la fête');
  await controle(page, ou0 + ' fête');
  await appuyer(page, '#versStade');
  await jusqua(page, async function () { return (await etat(page)).ecran === 'stade'; }, ou0 + ' : retour au stade');
}

async function toutJouer(nav, base, taille, clavier, o) {
  o = o || {}; o.taille = taille;
  var page = await ouvrir(nav, base, o), ages = AGE ? [+AGE] : [4, 7], a, i;
  page.nom += clavier ? ' clavier' : '';
  dit('— ' + page.nom);
  await controle(page, 'accueil');
  for (a = 0; a < ages.length; a++) {
    await appuyer(page, '#age' + ages[a]);
    await controle(page, ages[a] + ' ans stade');
    var ms = await page.evaluate(function (x) { return window.Olympiades.MISSIONS[x].map(function (m) { return m.id; }); }, ages[a]);
    for (i = 0; i < ms.length; i++) { if (SEUL && ms[i] !== SEUL) continue; try { await jouerMission(page, ages[a], i, clavier); } catch (err) { ok(false, page.nom + ' — ' + ages[a] + ' ans ' + ms[i] + ' : ' + err.message); await page.keyboard.press('Escape'); await attendre(100); if ((await etat(page)).ecran !== 'stade') { await page.keyboard.press('Escape'); await appuyer(page, '#age' + ages[a]); } } }
    await controle(page, ages[a] + ' ans stade fini');
    await appuyer(page, '#maison');
  }
  await controle(page, 'accueil à la fin');
  await page.context().close();
}

async function pannes(nav, base) {
  dit('— pannes et réglages');
  var page = await ouvrir(nav, base, { memo: '{"fait":{"4":["materiel","inconnu","materiel"],"7":"n’importe quoi"},"etoiles":{"4":{"materiel":9}},"muet":1}', requete: '' });
  await appuyer(page, '#age4'); await controle(page, 'mémoire abîmée');
  ok(await page.evaluate(function () { return document.querySelectorAll('.mission.fait').length === 1 && !document.querySelector('.mission.ferme'); }), 'mémoire abîmée : une épreuve faite, rien de fermé');
  await page.context().close();
  page = await ouvrir(nav, base, { memo: '{{{', requete: '' }); await appuyer(page, '#age7'); await controle(page, 'mémoire illisible'); await page.context().close();
  page = await ouvrir(nav, base, { sansPaquet: true, taille: [844, 390, true] });
  await appuyer(page, '#age4');
  for (var i = 0; i < 3; i++) await jouerMission(page, 4, i);
  await page.context().close();
  // le paquet de cartes : à la troisième épreuve réussie
  page = await ouvrir(nav, base, { taille: [390, 844, true] });
  await appuyer(page, '#age4');
  var info;
  for (i = 0; i < 3; i++) {
    await appuyer(page, '.mission[data-i="' + i + '"]');
    info = await page.evaluate(function (k) { return window.Olympiades.MISSIONS[4][k].manches.length; }, i);
    for (var m = 0; m < info; m++) { await jusqua(page, async function () { var e = await etat(page); return e.ecran === 'jeu' && e.i === m && !e.gagnee; }, 'paquet manche'); await jouerManche(page, 'paquet ' + i + ' ' + m); await appuyer(page, '#suite'); }
    await jusqua(page, async function () { return (await etat(page)).ecran === 'fete'; }, 'paquet fête');
    if (i < 2) await appuyer(page, '#versStade');
  }
  await controle(page, 'fête avec paquet');
  ok(await page.evaluate(function () { var a = document.querySelector('.cadeau a'); return !!a && /cartes\/index\.html\?age=4/.test(a.href) && JSON.parse(localStorage.getItem('cartes-album-4')).paquets === 1; }), 'un paquet de cartes à la troisième épreuve');
  await page.context().close();
}

(async function () {
  var serveur = await servir(), base = 'http://127.0.0.1:' + serveur.address().port, nav = await chromium.launch(), i;
  try {
    if (option('pannes')) await pannes(nav, base);
    else if (option('calme')) await toutJouer(nav, base, [390, 844, true], false, { calme: true, graine: 9 });
    else if (CLAVIER) await toutJouer(nav, base, [1366, 768, false], true, { graine: 7 });
    else {
      for (i = 0; i < TAILLES.length; i++) await toutJouer(nav, base, TAILLES[i], false, { graine: i + 1 });
      if (!VITE && !SEUL && !option('taille')) {
        await toutJouer(nav, base, [1366, 768, false], true, { graine: 7 });
        await toutJouer(nav, base, [390, 844, true], false, { calme: true, graine: 9 });
        await pannes(nav, base);
      }
    }
  } catch (err) { ok(false, 'arrêt : ' + (err.stack || err)); }
  await nav.close(); serveur.close();
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec' + (echecs.length > 1 ? 's' : ''));
  process.exit(echecs.length ? 1 : 0);
})();
