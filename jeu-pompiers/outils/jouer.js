#!/usr/bin/env node
// node outils/jouer.js [--vite] [--captures dossier] [--seul mission] [--age 4] [--taille 390x844d,1366x768] [--lent]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les missions, aux deux âges, de la première à la dernière manche,
// au doigt et à la souris, aux quatre tailles d'écran (390x844, 844x390, 1024x768 au doigt, 1366x768 à la souris), puis au clavier.
// À chaque manche : une erreur volontaire d'abord, puis la bonne réponse. Et à chaque étape : aucune erreur JavaScript,
// cibles tactiles >= 44 px, rien hors de l'écran, aucun texte coupé. Puis les bêtises d'un enfant et les pannes
// (mémoire abîmée ou interdite, pas de paquet.js, pas de voix, moins de mouvement, rechargement en pleine manche).
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), VITE = !!option('vite'), SEUL = option('seul'), AGE = option('age'), LENT = !!option('lent');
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

// o : { taille, calme, sansPaquet, init, memo, requete }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || [1024, 768, false];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: o.dpr || 1, hasTouch: !!t[2], reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !(o.sansPaquet && /Failed to load resource/.test(m.text()))) erreurs.push('console.error : ' + m.text()); });
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });      // pas de réseau pendant les essais
  if (o.sansPaquet) await page.route(/paquet\.js/, function (r) { r.abort(); });
  if (o.init) await page.addInitScript(o.init);
  if (o.memo !== undefined) await page.addInitScript(function (m) { if (!sessionStorage.getItem('pose')) { localStorage.setItem('pompiers-v1', m); sessionStorage.setItem('pose', '1'); } }, o.memo);
  await page.goto(base + '/jeu-pompiers/index.html?' + (o.requete === undefined ? 'tout&graine=1' + (LENT ? '' : '&presse') : o.requete));
  page.erreurs = erreurs; page.doigt = !!t[2]; page.nom = t[0] + 'x' + t[1] + (t[2] ? ' doigt' : ' souris');
  return page;
}
function attendre(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
async function toucher(page, x, y) { if (page.doigt) await page.touchscreen.tap(x, y); else await page.mouse.click(x, y); }
async function centre(page, sel) {
  var b = await page.evaluate(function (s) { var e = document.querySelector(s); if (!e) return null; var z = e.querySelector && e.querySelector(':scope > .zone'); var r = (z || e).getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, sel);
  if (!b) throw new Error('introuvable : ' + sel);
  return b;
}
async function appuyer(page, sel) { var c = await centre(page, sel); await toucher(page, c.x, c.y); }
function etat(page) { return page.evaluate(function () { var j = window.Pompiers.jeu; return { ecran: document.body.dataset.ecran, i: j.i, gagnee: j.gagnee, bloque: j.bloque, erreurs: j.erreurs, t: j.d && j.d.t, classe: document.getElementById('texte').className, texte: document.getElementById('texte').textContent }; }); }
function sol(page) { return page.evaluate(function () { return window.Pompiers.solution(); }); }
async function jusqua(page, f, quoi, ms) {
  var fin = Date.now() + (ms || 6000);
  while (Date.now() < fin) { if (await f()) return true; await attendre(40); }
  ok(false, page.nom + ' : attente trop longue — ' + quoi); return false;
}

/* ───────── le contrôle de la mise en page, dans la page ───────── */
function controleDansLaPage(MIN) {
  var pb = [], W = innerWidth, H = innerHeight, de = document.documentElement;
  function visible(e) { var s = getComputedStyle(e); if (s.visibility === 'hidden' || s.display === 'none' || +s.opacity === 0) return false; var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; }
  function nom(e) { return (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.className && e.className.baseVal === undefined && e.className ? '.' + String(e.className).split(' ')[0] : '')) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 30) + ' »'; }
  if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) pb.push('la page déborde : ' + de.scrollWidth + 'x' + de.scrollHeight);
  var ecran = document.querySelector('main > section:not([hidden])');
  // tout ce qui se touche : dans l'écran, et assez grand
  Array.prototype.forEach.call(document.querySelectorAll('button, a, [role="button"]'), function (e) {
    if (!visible(e) || e.closest('[hidden]')) return;
    var z = e.querySelector(':scope > .zone'), r = (z || e).getBoundingClientRect();
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors écran : ' + nom(e) + ' ' + Math.round(r.left) + ',' + Math.round(r.top) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height));
    if (!e.disabled && (r.width < MIN - 0.5 || r.height < MIN - 0.5)) pb.push('cible trop petite : ' + nom(e) + ' ' + Math.round(r.width * 10) / 10 + 'x' + Math.round(r.height * 10) / 10);
  });
  // les textes : entiers, dans leur boîte, dans l'écran
  var boites = ecran ? ecran.querySelectorAll('#texte, .mot, .nom, .option, .bac, .etape, .btn, h1, h2, p, .carte, .mission, .porte, .compte, .legende span, .hp, .quoi, .ou, .reste') : [];
  Array.prototype.forEach.call(document.querySelectorAll('#titre'), function (e) { if (visible(e) && e.scrollWidth > e.clientWidth + 1) pb.push('titre coupé : ' + nom(e)); });
  Array.prototype.forEach.call(boites, function (e) {
    if (!visible(e)) return;
    var r = e.getBoundingClientRect();
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('texte hors écran : ' + nom(e));
    if (e.scrollWidth > e.clientWidth + 2 || e.scrollHeight > e.clientHeight + 2) pb.push('texte qui déborde de sa boîte : ' + nom(e) + ' ' + e.scrollWidth + 'x' + e.scrollHeight + ' dans ' + e.clientWidth + 'x' + e.clientHeight);
    var g = document.createRange(); g.selectNodeContents(e); var t = g.getBoundingClientRect();
    if (t.width && (t.left < r.left - 2 || t.right > r.right + 2 || t.top < r.top - 3 || t.bottom > r.bottom + 3)) pb.push('texte plus grand que sa boîte : ' + nom(e));
  });
  // les grandes zones d'une manche ne se chevauchent pas et tiennent dans l'écran
  if (document.body.dataset.ecran === 'jeu') {
    var z = ['#consigne', '#scene', '#bas'].map(function (s) { var e = document.querySelector(s); return e && visible(e) ? [s, e.getBoundingClientRect()] : null; }).filter(Boolean);
    z.forEach(function (a, i) {
      if (a[1].bottom > H + 1 || a[1].right > W + 1) pb.push(a[0] + ' sort de l’écran');
      if (a[0] === '#scene' && (a[1].width < 120 || a[1].height < 90)) pb.push('scène trop petite : ' + Math.round(a[1].width) + 'x' + Math.round(a[1].height));
      z.slice(i + 1).forEach(function (b) { var ox = Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left), oy = Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top); if (ox > 2 && oy > 2) pb.push(a[0] + ' chevauche ' + b[0]); });
    });
    var barre = document.getElementById('barre').getBoundingClientRect(), c = document.getElementById('consigne').getBoundingClientRect();
    if (c.top < barre.bottom - 2) pb.push('la consigne passe sous la barre');
    // dans la scène et les commandes, chaque enfant direct reste dans sa zone
    ['#scene', '#bas'].forEach(function (s) { var p = document.querySelector(s); if (!p || !visible(p)) return; var pr = p.getBoundingClientRect(); Array.prototype.forEach.call(p.querySelectorAll(':scope > *, :scope > * > button'), function (e) { if (!visible(e)) return; var r = e.getBoundingClientRect(); if (r.left < pr.left - 3 || r.right > pr.right + 3 || r.top < pr.top - 3 || r.bottom > pr.bottom + 8) pb.push(nom(e) + ' sort de ' + s + ' (' + Math.round(r.width) + 'x' + Math.round(r.height) + ' dans ' + Math.round(pr.width) + 'x' + Math.round(pr.height) + ')'); }); });
  }
  if (document.body.dataset.ecran === 'fete') { var k = document.querySelector('.carton'); if (k && (k.scrollHeight > k.clientHeight + 2)) pb.push('le carton de la fête déborde'); }
  return pb;
}
var vues = 0;
async function controle(page, ou) {
  await page.evaluate(function () { return Promise.all(document.getAnimations().filter(function (a) { return a.effect && a.effect.getComputedTiming().iterations !== Infinity; }).map(function (a) { return a.finished.catch(function () {}); }).concat([new Promise(function (r) { setTimeout(r, 30); })])).then(function () {}); });
  var pb = await page.evaluate(controleDansLaPage, MIN);
  ok(pb.length === 0, page.nom + ' — ' + ou + ' : ' + pb.slice(0, 4).join(' | '));
  ok(page.erreurs.length === 0, page.nom + ' — ' + ou + ' : ' + page.erreurs.join(' | ')); page.erreurs.length = 0;
  if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); await page.screenshot({ path: path.join(CAPTURES, page.nom.replace(/ /g, '-') + '_' + String(++vues).padStart(3, '0') + '_' + ou.replace(/[^a-z0-9]+/gi, '-').slice(0, 50) + '.png') }); }
}

/* ───────── jouer une manche : une erreur exprès, puis juste ───────── */
async function jouerManche(page, ou, clavier) {
  var e = await etat(page), s = await sol(page), avant = e.erreurs, k, c;
  async function touche(sel) { if (clavier) { await page.evaluate(function (q) { document.querySelector(q).focus(); }, sel); await page.keyboard.press('Enter'); } else await appuyer(page, sel); }
  async function fauteAttendue(quoi) { var x = await etat(page); ok(x.erreurs === avant + 1 && x.classe === 'aide' && !x.gagnee, page.nom + ' — ' + ou + ' : l’erreur volontaire (' + quoi + ') doit être signalée, sans rien casser'); avant = x.erreurs; await controle(page, ou + ' erreur'); }
  if (s.sorte === 'choix') {
    if (s.faux.length) { await touche('.option[data-k="' + s.faux[0] + '"]'); await fauteAttendue('mauvaise réponse'); }
    await touche('.option[data-k="' + s.bon[0] + '"]');
  } else if (s.sorte === 'tri') {
    for (k = 0; k < 20; k++) {
      await jusqua(page, async function () { var x = await etat(page); return !x.bloque || x.gagnee; }, ou + ' carte suivante');
      if ((await etat(page)).gagnee) break;
      s = await sol(page);
      if (k === 0 && s.faux.length) { await touche('.bac[data-b="' + s.faux[0] + '"]'); await fauteAttendue('mauvaise case'); }
      await touche('.bac[data-b="' + (k === 1 && s.aussi.length ? s.aussi[0] : s.bon) + '"]');
    }
  } else if (s.sorte === 'ordre') {
    if (s.faux.length) { await touche('.etape[data-k="' + s.faux[s.faux.length - 1] + '"]'); await fauteAttendue('mauvais ordre'); }
    for (k = 0; k < 8 && !(await etat(page)).gagnee; k++) { s = await sol(page); await touche('.etape[data-k="' + s.bon + '"]'); }
  } else if (s.sorte === 'piece') {
    await touche('.objet[data-id="' + s.faux[0] + '"]'); await fauteAttendue('objet sans danger');
    for (k = 0; k < s.bon.length; k++) { await touche('.objet[data-id="' + s.bon[k] + '"]'); if (k === 0) await controle(page, ou + ' trouvé'); }
    await touche('.objet[data-id="' + s.faux[0] + '"]');           // une touche de trop pendant l'attente : rien ne doit casser
  } else if (s.sorte === 'lance') {
    if (!clavier) { await toucher(page, s.vide.x, s.vide.y); ok(!(await etat(page)).gagnee, ou + ' : arroser à côté ne fait rien gagner'); }
    for (k = 0; k < 40; k++) {
      s = await sol(page); if (!s.cibles.length) break;
      if (clavier) { await page.evaluate(function () { document.querySelector('.cible:not(.eteinte)').focus(); }); await page.keyboard.press('Enter'); } else await toucher(page, s.cibles[0].x, s.cibles[0].y);
      if (k === 1) await controle(page, ou + ' arrosage');
    }
  } else if (s.sorte === 'echelle') {
    var dir = function (a) { return clavier ? page.keyboard.press({ h: 'ArrowUp', b: 'ArrowDown', g: 'ArrowLeft', d: 'ArrowRight' }[a]) : appuyer(page, '.manette[data-a="' + a + '"]'); };
    if (s.arbres > 1 && s.pos !== s.vaA) { for (k = 0; k <= s.haut; k++) await dir('h'); await fauteAttendue('mauvais arbre'); }
    for (k = 0; k < 60; k++) {
      await jusqua(page, async function () { return !(await sol(page)).anim; }, ou + ' descente du chat');
      if ((await etat(page)).gagnee) break;
      s = await sol(page);
      if (s.pos !== s.vaA) await dir(s.pos > s.vaA ? 'g' : 'd'); else await dir(s.L < s.vaL ? 'h' : 'b');
    }
  } else if (s.sorte === 'plan') {
    var vuFumee = false, pas = async function (de, a) { if (clavier) await page.keyboard.press(await fl(page, de, a)); else await appuyer(page, '.case[data-c="' + a[0] + ',' + a[1] + '"]'); };
    if (clavier) await page.evaluate(function () { document.querySelector('#scene svg').focus(); });
    // d'abord l'erreur : aller jusqu'à une case voisine de la fumée (ou de l'ascenseur) et vouloir y entrer
    var piege = await page.evaluate(function () {
      var p = window.Pompiers.jeu.S.p, vu = {}, file = [[p.depart]], d4 = [[1, 0], [-1, 0], [0, 1], [0, -1]];
      vu[p.depart.join(',')] = 1;
      while (file.length) {
        var ch = file.shift(), c = ch[ch.length - 1];
        for (var i = 0; i < 4; i++) {
          var x = c[0] + d4[i][0], y = c[1] + d4[i][1]; if (!p.ouvert(c[0], c[1], d4[i][0], d4[i][1])) continue;
          var t = p.cases[y][x]; if (t === 'F' || t === 'A') return { chemin: ch, vers: [x, y] };
          if (!vu[x + ',' + y]) { vu[x + ',' + y] = 1; file.push(ch.concat([[x, y]])); }
        }
      }
      return null;
    });
    if (piege) {
      for (k = 1; k < piege.chemin.length; k++) await pas(piege.chemin[k - 1], piege.chemin[k]);
      await pas(piege.chemin[piege.chemin.length - 1], piege.vers);
      await fauteAttendue('traverser la fumée ou prendre l’ascenseur'); vuFumee = true;
      await appuyer(page, '[data-a="efface"]');
      ok((await sol(page)).ici.length === 1, ou + ' : « Recommencer » efface le chemin');
      if (clavier) await page.evaluate(function () { document.querySelector('#scene svg').focus(); });
    }
    for (k = 1; k < s.chemin.length; k++) {
      await pas(s.chemin[k - 1], s.chemin[k]);
      if (k === 3 && !clavier) { await appuyer(page, '.case[data-c="' + s.chemin[1][0] + ',' + s.chemin[1][1] + '"]'); ok((await sol(page)).ici.length === 2, ou + ' : toucher une case du chemin fait revenir en arrière'); await pas(s.chemin[1], s.chemin[2]); await pas(s.chemin[2], s.chemin[3]); }
      if (k === 3 && clavier) { await page.keyboard.press('Backspace'); ok((await sol(page)).ici.length === 3, ou + ' : la touche Retour efface un pas'); await pas(s.chemin[2], s.chemin[3]); }
    }
    if (s.interdits.length) ok(vuFumee, ou + ' : le chemin sûr doit longer au moins une case interdite (' + s.plan + ')');
  } else ok(false, ou + ' : sorte de manche inconnue ' + JSON.stringify(s));
  await jusqua(page, async function () { return (await etat(page)).gagnee; }, ou + ' : la manche doit se gagner', 9000);
  e = await etat(page);
  ok(e.classe === 'su' && e.texte.length > 10, page.nom + ' — ' + ou + ' : à la fin, Pimpon dit ce qu’il faut retenir');
  await controle(page, ou + ' gagné');
}
async function fl(page, a, b) { var tr = await page.evaluate(function () { return window.Pompiers.jeu.S.tr; }), d = [b[0] - a[0], b[1] - a[1]]; if (tr) d = [d[1], d[0]]; return d[0] > 0 ? 'ArrowRight' : d[0] < 0 ? 'ArrowLeft' : d[1] > 0 ? 'ArrowDown' : 'ArrowUp'; }

async function jouerMission(page, age, i, clavier) {
  var infos = await page.evaluate(function (a) { return window.Pompiers.MISSIONS[a[0]][a[1]]; }, [age, i]), ou0 = age + ' ans ' + infos.id;
  await appuyer(page, '.mission[data-i="' + i + '"]');
  for (var m = 0; m < infos.manches.length; m++) {
    var ou = ou0 + ' ' + (m + 1);
    await jusqua(page, async function () { var e = await etat(page); return e.ecran === 'jeu' && e.i === m && !e.gagnee; }, ou + ' : la manche doit s’ouvrir');
    await attendre(120);
    await controle(page, ou + ' début');
    await jouerManche(page, ou, clavier);
    if (clavier) await page.keyboard.press('Enter'); else await appuyer(page, '#suite');
  }
  await jusqua(page, async function () { return (await etat(page)).ecran === 'fete'; }, ou0 + ' : la fête');
  await attendre(150);
  await controle(page, ou0 + ' fête');
  await appuyer(page, '#versCaserne');
  await controle(page, ou0 + ' retour caserne');
}

async function toutJouer(nav, base, taille, clavier) {
  var page = await ouvrir(nav, base, { taille: taille });
  if (clavier) page.nom += ' clavier';
  dit('— ' + page.nom);
  await controle(page, 'accueil');
  for (var a = 0; a < 2; a++) {
    var age = [4, 7][a]; if (AGE && +AGE !== age) continue;
    if ((await etat(page)).ecran === 'caserne') await appuyer(page, '#maison');
    await appuyer(page, '#age' + age);
    await controle(page, age + ' ans caserne');
    var nb = await page.evaluate(function (x) { return window.Pompiers.MISSIONS[x].map(function (m) { return m.id; }); }, age);
    for (var i = 0; i < nb.length; i++) { if (SEUL && nb[i] !== SEUL) continue; await jouerMission(page, age, i, clavier); }
    if (!SEUL) {
      var m = await page.evaluate(function () { return JSON.parse(localStorage.getItem('pompiers-v1')); });
      ok(m.fait[age].length === nb.length, page.nom + ' : toutes les missions de ' + age + ' ans sont notées réussies (' + m.fait[age].length + '/' + nb.length + ')');
      var album = await page.evaluate(function (x) { return JSON.parse(localStorage.getItem('cartes-album-' + x) || '{}'); }, age);
      ok(album.paquets === Math.floor(nb.length / 3), page.nom + ' : ' + Math.floor(nb.length / 3) + ' paquets de cartes gagnés à ' + age + ' ans (' + album.paquets + ')');
    }
  }
  await page.context().close();
}

/* ───────── les bêtises et les pannes ───────── */
async function scenes(nav, base) {
  dit('— bêtises et pannes');
  var page, e;
  // sans ?tout : seules les deux premières missions sont ouvertes, les autres s'ouvrent une à une
  page = await ouvrir(nav, base, { requete: 'graine=2&presse' });
  await appuyer(page, '#age4');
  e = await page.evaluate(function () { return Array.prototype.map.call(document.querySelectorAll('.mission'), function (b) { return b.disabled; }); });
  ok(e.filter(function (x) { return !x; }).length === 2 && !e[0] && !e[1], 'au début, deux missions ouvertes seulement');
  await jouerMission(page, 4, 0);
  e = await page.evaluate(function () { return Array.prototype.map.call(document.querySelectorAll('.mission'), function (b) { return b.disabled; }); });
  ok(e.filter(function (x) { return !x; }).length === 3, 'une mission réussie en ouvre une autre');
  // rechargement en pleine manche, puis touches très rapides partout
  await appuyer(page, '.mission[data-i="1"]'); await attendre(200);
  await page.reload(); await attendre(200);
  ok((await etat(page)).ecran === 'accueil', 'après un rechargement, on revient à l’accueil'); ok((await page.evaluate(function () { return document.querySelector('#age4 .ou').textContent; })).indexOf('1 /') === 0, 'la mission réussie est gardée');
  await appuyer(page, '#age4'); await appuyer(page, '.mission[data-i="1"]'); await attendre(150);
  for (var k = 0; k < 40; k++) { await page.mouse.click(60 + (k * 97) % 900, 120 + (k * 61) % 600); }
  await page.keyboard.press('Escape'); ok((await etat(page)).ecran === 'caserne', 'Échap ramène à la caserne');
  await page.keyboard.press('Escape'); ok((await etat(page)).ecran === 'accueil', 'Échap ramène à l’accueil');
  ok(page.erreurs.length === 0, 'touches au hasard : ' + page.erreurs.join(' | ')); await page.context().close();
  // le bouton du son se retient
  page = await ouvrir(nav, base, {}); await appuyer(page, '#son');
  ok(await page.evaluate(function () { return JSON.parse(localStorage.getItem('pompiers-v1')).muet === true && document.getElementById('son').getAttribute('aria-pressed') === 'true'; }), 'le son coupé est retenu');
  await page.reload(); ok(await page.evaluate(function () { return document.getElementById('son').getAttribute('aria-pressed') === 'true'; }), 'le son reste coupé après rechargement'); await page.context().close();
  // mémoire abîmée
  var abimes = ['{', '"bonjour"', '{"fait":{"4":"oui","7":[null,"plan","plan","inconnu"]},"etoiles":{"7":{"plan":99}},"paquets":[]}', '{"fait":[1,2,3]}', 'null'];
  for (k = 0; k < abimes.length; k++) {
    page = await ouvrir(nav, base, { memo: abimes[k] }); await appuyer(page, '#age7'); await controle(page, 'mémoire abîmée ' + k); await jouerMission(page, 7, 0); await page.context().close();
  }
  // mémoire interdite, pas de voix, pas de son, pas de paquet.js, moins de mouvement
  page = await ouvrir(nav, base, { sansPaquet: true, calme: true, taille: [390, 844, true], init: function () {
    Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); try { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); } catch (e) { /* */ }
    window.AudioContext = undefined; window.webkitAudioContext = undefined;
  } });
  page.nom = 'pannes';
  await appuyer(page, '#age4');
  for (k = 0; k < 3; k++) await jouerMission(page, 4, k);
  await jouerMission(page, 4, 6);
  ok(await page.evaluate(function () { return !document.querySelector('.cadeau a'); }), 'sans paquet.js, aucun lien vers un paquet');
  await page.context().close();
  // avec le son et la voix (fausse voix qui compte ce qu'on lui fait dire)
  page = await ouvrir(nav, base, { requete: 'tout&graine=3&presse', init: function () {
    window.dits = []; window.SpeechSynthesisUtterance = function (t) { this.text = t; };
    Object.defineProperty(window, 'speechSynthesis', { value: { speak: function (u) { window.dits.push(u.text); }, cancel: function () {}, getVoices: function () { return []; }, addEventListener: function () {} } });
  } });
  await appuyer(page, '#age4'); await appuyer(page, '.mission[data-i="0"]'); await attendre(200);
  e = await page.evaluate(function () { return window.dits; });
  ok(e.length >= 2 && /pouce vert/.test(e[e.length - 1]), 'à 4 ans, la consigne est dite à voix haute : ' + JSON.stringify(e.slice(-1)));
  await appuyer(page, '#redire'); ok((await page.evaluate(function () { return window.dits.length; })) === e.length + 1, 'le bouton de la barre redit la consigne');
  await appuyer(page, '#tete'); ok((await page.evaluate(function () { return window.dits.length; })) === e.length + 2, 'toucher Pimpon redit la consigne');
  var s = await sol(page); await appuyer(page, '.bac[data-b="' + s.faux[0] + '"]');
  ok(/danger/i.test(await page.evaluate(function () { return window.dits[window.dits.length - 1]; })), 'après une erreur, l’aide est dite');
  ok(page.erreurs.length === 0, 'voix : ' + page.erreurs.join(' | ')); await page.context().close();
  // rotation de l'écran en pleine manche dessinée
  page = await ouvrir(nav, base, { taille: [844, 390, true] }); page.nom = 'rotation';
  await appuyer(page, '#age7'); await appuyer(page, '.mission[data-i="6"]'); await attendre(200);
  await page.setViewportSize({ width: 390, height: 844 }); await attendre(300); await controle(page, 'plan après rotation'); await jouerManche(page, 'plan après rotation');
  await appuyer(page, '#maison'); await appuyer(page, '#maison'); await appuyer(page, '#age4'); await appuyer(page, '.mission[data-i="7"]'); await attendre(200);
  await page.setViewportSize({ width: 844, height: 390 }); await attendre(300); await controle(page, 'échelle après rotation'); await jouerManche(page, 'échelle après rotation');
  await page.context().close();
}

(async function () {
  var serveur = await servir(), base = 'http://127.0.0.1:' + serveur.address().port, nav = await chromium.launch();
  try {
    if (option('clavier')) await toutJouer(nav, base, [1366, 768, false], true);
    else for (var t = 0; t < TAILLES.length; t++) await toutJouer(nav, base, TAILLES[t], false);
    if (!option('taille') && !option('clavier') && !SEUL) { await toutJouer(nav, base, [1366, 768, false], true); if (!VITE) await scenes(nav, base); }
    if (option('scenes') && (option('taille') || option('clavier') || SEUL)) await scenes(nav, base);
  } catch (e) { ok(false, 'arrêt : ' + (e && e.stack || e)); }
  await nav.close(); serveur.close();
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec' + (echecs.length > 1 ? 's' : ''));
  if (echecs.length) { dit(echecs.slice(0, 60).map(function (x) { return ' - ' + x; }).join('\n')); process.exit(1); }
})();
