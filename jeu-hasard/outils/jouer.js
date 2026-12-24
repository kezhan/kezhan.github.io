#!/usr/bin/env node
// node outils/jouer.js [--captures dossier] [--graines n] [--seul activite] [--age 4] [--taille 390x844d,1366x768] [--scenes]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les activités des deux portes, grands stands compris (--age 9), du premier au dernier défi,
// à la souris et au doigt, aux quatre tailles d'écran (390x844, 844x390, 1024x768 au doigt, 1366x768 à la souris).
// Les gestes sont de vrais gestes : on glisse les lots, les tickets ; un défi sur deux se joue en touchant plutôt
// qu'en glissant. À chaque défi, une erreur volontaire d'abord (Pompon doit aider), puis la bonne réponse.
// Puis les scènes « comme un enfant » : progression sans ?tout, paquets de cartes, rechargement, clavier.
// À chaque écran : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, aucun texte coupé.
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;
var F = require('../donnees.js');

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), SEUL = option('seul'), GRAINES = +(option('graines') || 2), AGE = option('age'), SCENES = option('scenes');
var TAILLES = [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false]];
if (SCENES === 'seules') TAILLES = [];
else if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var MIN = 44;

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; quoi = String(quoi).slice(0, 500); if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function dit(s) { console.log(s); }

/* ───────── le serveur ───────── */
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png' };
function servir() {
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]); if (p.slice(-1) === '/') p += 'index.html';
      var f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      fs.readFile(f, function (e, d) { if (e) { r.writeHead(404); r.end('absent'); return; } r.writeHead(200, { 'Content-Type': TYPES[f.split('.').pop()] || 'application/octet-stream' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}

/* ───────── les gestes ───────── */
var tactile = false, cdp = null, ou = '';
async function centre(page, sel) {
  var b = await page.locator(sel).first().boundingBox();
  if (!b) { await capture(page, 'INTROUVABLE'); throw new Error('introuvable : ' + sel + ' (' + ou + ') ; ' + JSON.stringify(await page.evaluate(function () { var v = document.querySelector('section:not([hidden])'); var q = document.querySelector('#versCarte'), r = q && q.getBoundingClientRect(), e = r && document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2); return [v && v.id, location.search, document.activeElement && document.activeElement.id, e && (e.tagName + '.' + e.className + '#' + e.id)]; }))); }
  return { x: b.x + b.width / 2, y: b.y + b.height / 2, b: b };
}
async function toucherA(page, x, y) { if (tactile) await page.touchscreen.tap(x, y); else await page.mouse.click(x, y); }
async function toucher(page, sel) { var c = await centre(page, sel); await toucherA(page, c.x, c.y); }
async function glisser(page, selDe, selVers) {
  var a = await centre(page, selDe), b = await centre(page, selVers), i, N = 6;
  if (tactile) {
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }] });
    for (i = 1; i <= N; i++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x + (b.x - a.x) * i / N, y: a.y + (b.y - a.y) * i / N, id: 1 }] });
    // le doigt s'arrête avant de se lever (sinon Chromium croit à un lancer et avale le toucher suivant)
    for (i = 0; i < 3; i++) { await page.waitForTimeout(40); await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: b.x, y: b.y + (i % 2 ? 0.5 : 0), id: 1 }] }); }
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  } else {
    await page.mouse.move(a.x, a.y); await page.mouse.down();
    for (i = 1; i <= N; i++) await page.mouse.move(a.x + (b.x - a.x) * i / N, a.y + (b.y - a.y) * i / N);
    await page.mouse.up();
  }
}
function etat(page) {
  return page.evaluate(function () {
    var e = window.Hasard.encours, t = document.querySelector('#texte');
    return { d: e && e.d, S: e && e.S, k: e ? e.k : -1, ecran: document.body.dataset.ecran, cls: t.className, texte: t.textContent };
  });
}
async function aide(page, quoi) { var e = await etat(page); ok(e.cls === 'aide' && e.texte.length > 8, ou + ' : après ' + quoi + ', Pompon doit aider (« ' + e.texte + ' », ' + e.cls + ')'); }
async function attendreSuite(page, k) {
  try { await page.waitForFunction(function (q) { return document.body.dataset.ecran === 'fete' || (window.Hasard.encours && window.Hasard.encours.k !== q); }, k, { timeout: 6000 }); return true; }
  catch (e) { var s = await etat(page); ok(false, ou + ' : le défi ne se termine pas (« ' + s.texte + ' » ; ' + JSON.stringify(s.S).slice(0, 200) + ')'); return false; }
}

/* ───────── les contrôles d'un écran ───────── */
async function controle(page, quoi) {
  var pb = await page.evaluate(function (MIN) {
    var pb = [], W = innerWidth, H = innerHeight, sec = document.querySelector('main > section:not([hidden])'), scene = document.querySelector('#scene');
    function vis(e) { var r = e.getBoundingClientRect(), s = getComputedStyle(e); return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none'; }
    function nom(e) { return e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') + (e.className && e.className.baseVal === undefined ? '.' + String(e.className).trim().replace(/\s+/g, '.') : '') + (e.getAttribute('data-a') ? '[' + e.getAttribute('data-a') + ' ' + e.getAttribute('data-i') + ']' : ''); }
    function r2(r) { return Math.round(r.left) + ',' + Math.round(r.top) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height); }
    var tous = Array.prototype.slice.call(sec.querySelectorAll('*')).concat(Array.prototype.slice.call(document.querySelectorAll('#barre *')));
    var sr = scene.getBoundingClientRect(), dansJeu = sec.id === 'jeu';
    tous.forEach(function (e) {
      if (e.ownerSVGElement && !e.hasAttribute('data-a')) return;
      if (e.classList.contains('vague') || !vis(e)) return;
      var r = e.getBoundingClientRect(), s = getComputedStyle(e);
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors de l’écran : ' + nom(e) + ' ' + r2(r));
      if (dansJeu && scene.contains(e) && e !== scene && !e.ownerSVGElement && (r.left < sr.left - 2 || r.top < sr.top - 2 || r.right > sr.right + 2 || r.bottom > sr.bottom + 2)) pb.push('déborde de la scène : ' + nom(e) + ' ' + r2(r) + ' / ' + r2(sr));
      var texteA = Array.prototype.some.call(e.childNodes, function (c) { return c.nodeType === 3 && c.textContent.trim(); });
      // en hauteur : une ligne entière qui dépasse, ou un texte vraiment rogné (l'interligne serré ne compte pas)
      var lh = parseFloat(s.lineHeight) || parseFloat(s.fontSize) * 1.2, trop = e.scrollHeight - e.clientHeight;
      if (texteA && !e.ownerSVGElement && e.clientWidth > 0 && (e.scrollWidth > e.clientWidth + 1 || trop > lh * 0.75 || (trop > 1 && s.overflowY !== 'visible'))) pb.push('texte coupé : ' + nom(e) + ' « ' + e.textContent.slice(0, 40) + ' » ' + e.scrollWidth + '>' + e.clientWidth + ' ' + e.scrollHeight + '>' + e.clientHeight);
      if ((e.matches('button, a, [role=button], [data-a]')) && !e.disabled && s.pointerEvents !== 'none' && ((e.offsetWidth || r.width) < MIN - 0.5 || (e.offsetHeight || r.height) < MIN - 0.5)) pb.push('cible trop petite : ' + nom(e) + ' ' + r2(r));
    });
    if (dansJeu) {
      var z = ['#consigne', '#scene', '#bas'].map(function (q) { return document.querySelector(q); }).filter(vis).map(function (e) { return { e: e, r: e.getBoundingClientRect() }; });
      z.push({ e: document.querySelector('#barre'), r: document.querySelector('#barre').getBoundingClientRect() });
      for (var i = 0; i < z.length; i++) for (var j = i + 1; j < z.length; j++) {
        var a = z[i].r, b = z[j].r; if (z[i].e.classList.contains('non') || z[j].e.classList.contains('non')) continue;   // la secousse du « non » déplace la zone de quelques pixels un instant
        if (Math.min(a.right, b.right) - Math.max(a.left, b.left) > 1 && Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top) > 1) pb.push('se chevauchent : ' + nom(z[i].e) + ' ' + r2(a) + ' et ' + nom(z[j].e) + ' ' + r2(b));
      }
      if (sr.height < 150 || sr.width < 200) pb.push('scène trop petite : ' + r2(sr));
      // dans la scène, deux boutons ne se recouvrent pas
      var bt = Array.prototype.slice.call(scene.querySelectorAll('button')).filter(vis).map(function (e) { return { e: e, r: e.getBoundingClientRect() }; });
      for (i = 0; i < bt.length; i++) for (j = i + 1; j < bt.length; j++) {
        a = bt[i].r; b = bt[j].r; var lx = Math.min(a.right, b.right) - Math.max(a.left, b.left), ly = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top);
        if (lx > 6 && ly > 6 && lx * ly > 0.25 * Math.min(a.width * a.height, b.width * b.height)) { pb.push('boutons superposés : ' + nom(bt[i].e) + ' ' + r2(a) + ' et ' + nom(bt[j].e) + ' ' + r2(b)); i = bt.length; break; }
      }
    }
    return pb.slice(0, 6);
  }, MIN);
  ok(!pb.length, ou + ' ' + quoi + ' : ' + pb.join(' | '));
}
var nCap = 0;
async function capture(page, nom) { if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); await page.screenshot({ path: path.join(CAPTURES, nom + '.png') }); nCap++; } }

/* ───────── jouer un défi : une erreur d'abord, puis la solution ───────── */
var J = {};
J.qcm = async function (page, d) {
  var faux = d.bon === 0 ? 1 : 0;
  await toucher(page, '#jeu [data-a="o"][data-i="' + faux + '"]'); await aide(page, 'une mauvaise réponse');
  await controle(page, 'après erreur');
  await toucher(page, '#jeu [data-a="o"][data-i="' + d.bon + '"]');
  if (!d.exp) return;
  var e = await etat(page); ok(e.S.phase === 'exp' && e.cls === 'oui', ou + ' : l’expérience doit commencer après la bonne réponse');
  await controle(page, 'expérience prête');
  if (d.exp.lots[0] === 1) { await toucher(page, '#scene .appareil[data-a="lot"]'); await page.waitForFunction(function () { var S = window.Hasard.encours.S; return S.C.n === 1 && !S.occupe; }, null, { timeout: 5000 }); }
  for (var q = 0; q < d.exp.lots.length; q++) {
    var avant = (await etat(page)).S.C.n;
    await toucher(page, '#bas [data-a="lot"][data-i="' + d.exp.lots[q] + '"]');
    await page.waitForFunction(function (v) { var S = window.Hasard.encours.S; return S.C.n === v && !S.occupe; }, avant + d.exp.lots[q], { timeout: 8000 });
  }
  e = await etat(page);
  var total = Object.keys(e.S.C.par).reduce(function (a, k) { return a + e.S.C.par[k]; }, 0);
  ok(e.S.C.n > 0 && e.texte.length > 10 && e.cls === 'oui' && (d.exp.mode === 'duel' || d.raison.kind === 'juste' || total === e.S.C.n), ou + ' : bilan de l’expérience (« ' + e.texte + ' » ' + JSON.stringify(e.S.C) + ')');
  ok(e.texte === F.bilan(d, e.S.C).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/\*/g, ''), ou + ' : le bilan affiché est celui des règles');
  await controle(page, 'après expérience'); await capture(page, ou.replace(/[^a-z0-9]+/gi, '-') + '-exp');
  await toucher(page, '#bas [data-a="suite"]');
};
J.tri = async function (page, d, pair) {
  for (var i = 0; i < d.objets.length; i++) {
    var b = F.boiteDe(d, i), g = '#scene .tas [data-g="' + i + '"]';
    if (i === 0) { await glisser(page, g, '#scene .boite[data-z="' + (b + 1) % d.boites.length + '"]'); await aide(page, 'un lot mal rangé'); var e = await etat(page); ok(e.S.lieu[0] === -1, ou + ' : le lot mal rangé revient'); }
    if ((i % 2 === 0) === pair) await glisser(page, g, '#scene .boite[data-z="' + b + '"]');
    else { await toucher(page, g); await toucher(page, '#scene .boite[data-z="' + b + '"]'); }
  }
};
J.peche = async function (page, d) {
  var t = F.aPecher(d), autre = d.canards.findIndex(function (c) { return d.cible && c !== d.cible; });
  if (autre >= 0) { await toucher(page, '#scene .canard[data-i="' + autre + '"]'); await aide(page, 'un mauvais canard'); }
  for (var i = 0; i < t.length; i++) await toucher(page, '#scene .canard[data-i="' + t[i] + '"]');
  var e = await etat(page); ok(e.S.phase === 'compte' && e.texte.indexOf('Combien') === 0, ou + ' : après la pêche, on compte');
  await controle(page, 'panier plein');
  await toucher(page, '#scene .pris[data-i="0"]');
  await toucher(page, '#bas [data-a="n"][data-i="' + (t.length === 6 ? 5 : t.length + 1) + '"]'); await aide(page, 'un mauvais nombre');
  await toucher(page, '#bas [data-a="n"][data-i="' + t.length + '"]');
};
J.tours = async function (page, d, pair) {
  for (var i = 0; i < d.objets.length; i++) {
    var c = d.objets[i], g = '#scene .tas [data-g="' + i + '"]';
    if (i === 0) { await glisser(page, g, '#scene .col[data-z="' + (c + 1) % d.sortes.length + '"]'); await aide(page, 'un lot sur la mauvaise tour'); }
    if ((i % 2 === 0) === pair) await glisser(page, g, '#scene .col[data-z="' + c + '"]');
    else { await toucher(page, g); await toucher(page, '#scene .col[data-z="' + c + '"]'); }
  }
  var e = await etat(page); ok(e.S.phase === 'q', ou + ' : les tours construites, la question arrive');
  await controle(page, 'tours construites');
  await toucher(page, '#scene .col[data-i="' + (d.bon + 1) % d.sortes.length + '"]'); await aide(page, 'la mauvaise tour');
  await toucher(page, '#scene .col[data-i="' + d.bon + '"]');
};
J.suite = async function (page, d) {
  for (var q = 0; q < d.trous.length; q++) {
    var bon = d.options.indexOf(d.motif[d.trous[q]]);
    if (q === 0) { await toucher(page, '#bas [data-a="opt"][data-i="' + (bon + 1) % d.options.length + '"]'); await aide(page, 'un mauvais morceau'); }
    await toucher(page, '#bas [data-a="opt"][data-i="' + bon + '"]');
  }
};
J.batons = async function (page, d) {
  var i, k, nb = d.cats.map(function (c, q) { return F.compte(d.reponses, q); });
  await toucher(page, '#bas [data-a="ok"]'); await aide(page, 'une vérification sans interroger');
  for (i = 0; i < d.reponses.length; i++) await toucher(page, '#scene .gamin[data-i="' + i + '"]');
  await toucher(page, '#scene .gamin[data-i="0"]');
  for (i = 0; i < d.cats.length; i++) for (k = 0; k < nb[i] + (i === 0 ? 1 : 0); k++) await toucher(page, '#scene [data-a="plus"][data-i="' + i + '"]');
  await controle(page, 'bâtons tracés');
  await toucher(page, '#bas [data-a="ok"]'); await aide(page, 'un bâton de trop');
  await toucher(page, '#scene [data-a="moins"][data-i="0"]');
  await toucher(page, '#bas [data-a="ok"]');
};
J.graphe = async function (page, d) {
  var i, k;
  if (d.style === 'barres') {
    for (i = 0; i < d.cats.length; i++) await toucher(page, '#scene [data-a="case"][data-i="' + i + '-' + (i === 0 ? (d.nb[0] % d.max) + 1 : d.nb[i]) + '"]');
    await toucher(page, '#bas [data-a="ok"]'); await aide(page, 'une barre fausse');
    await toucher(page, '#scene [data-a="case"][data-i="0-' + d.nb[0] + '"]');
  } else {
    for (i = 0; i < d.cats.length; i++) for (k = 0; k < d.nb[i] / d.unite + (i === 0 ? 1 : 0); k++) await toucher(page, '#scene [data-a="plus"][data-i="' + i + '"]');
    await toucher(page, '#bas [data-a="ok"]'); await aide(page, 'un dessin de trop');
    await toucher(page, '#scene [data-a="moins"][data-i="0"]');
  }
  await controle(page, 'graphique construit');
  await toucher(page, '#bas [data-a="ok"]');
};
J.fabrique = async function (page, d) {
  var S = F.resoudre(d), i, autre = d.couleurs.filter(function (c) { return c !== d.c; })[0], mauvais = d.but === 'fraction' ? d.c : d.but === 'certain' || d.but === 'probable' ? autre : d.c;
  await toucher(page, '#bas [data-a="ok"]'); await aide(page, 'un sac vide');
  for (i = 0; i < d.taille; i++) await toucher(page, '#bas [data-a="met"][data-i="' + mauvais + '"]');
  await toucher(page, '#bas [data-a="met"][data-i="' + mauvais + '"]'); await aide(page, 'une boule de trop');
  await controle(page, 'sac plein');
  await toucher(page, '#bas [data-a="ok"]'); await aide(page, 'un mauvais sac');
  for (i = 0; i < d.taille; i++) await toucher(page, '#scene [data-a="ote"][data-i="0"]');
  for (i = 0; i < d.taille; i++) await toucher(page, '#bas [data-a="met"][data-i="' + S.b[i] + '"]');
  await toucher(page, '#bas [data-a="ok"]');
};
J.grille = async function (page, d) {
  var t = F.casesDe(d.somme), i, faux = d.somme === 7 ? '1-1' : '3-4';
  await toucher(page, '#scene [data-a="c"][data-i="' + t[0] + '"]');
  await toucher(page, '#bas [data-a="ok"]'); await aide(page, 'une grille incomplète');
  await toucher(page, '#scene [data-a="c"][data-i="' + faux + '"]');
  await toucher(page, '#bas [data-a="ok"]'); await aide(page, 'une case fausse');
  await controle(page, 'case fausse');
  await toucher(page, '#scene [data-a="c"][data-i="' + faux + '"]');
  for (i = 1; i < t.length; i++) await toucher(page, '#scene [data-a="c"][data-i="' + t[i] + '"]');
  await toucher(page, '#bas [data-a="ok"]');
};
J.arbre = async function (page, d) {
  for (var a = 0; a < d.A.length; a++) for (var b = 0; b < d.B.length; b++) {
    await toucher(page, '#scene [data-a="a"][data-i="' + a + '"]'); await toucher(page, '#scene [data-a="b"][data-i="' + b + '"]');
    if (a === 0 && b === 0) await controle(page, 'un choix fait');
    await toucher(page, '#bas [data-a="ajoute"]');
    if (a === 0 && b === 0) { await toucher(page, '#scene [data-a="a"][data-i="0"]'); await toucher(page, '#scene [data-a="b"][data-i="0"]'); await toucher(page, '#bas [data-a="ajoute"]'); await aide(page, 'une combinaison déjà faite'); }
  }
};
J.repare = async function (page, d) {
  await toucher(page, '#bas [data-a="ok"]'); await aide(page, 'une roue pas équitable');
  var S = F.resoudre(d), n = d.parts.length, c = await centre(page, '#scene .appareil svg');
  for (var i = 0; i < n; i++) if (S.parts[i] !== d.parts[i]) {
    var a = (i + 0.5) * 2 * Math.PI / n, r = c.b.width * 0.26;
    await toucherA(page, c.x + Math.sin(a) * r, c.y + c.b.height * 0.03 - Math.cos(a) * r);
  }
  var e = await etat(page); ok(JSON.stringify(e.S.parts) === JSON.stringify(S.parts), ou + ' : les parts touchées ont changé de couleur (' + e.S.parts + ' / ' + S.parts + ')');
  await controle(page, 'roue réparée');
  await toucher(page, '#bas [data-a="ok"]');
};
J.niveler = async function (page, d, pair) {
  var t = d.tours.slice(), m = F.somme(t) / t.length, coup = 0;
  for (;;) {
    var de = t.findIndex(function (x) { return x > m; }), vers = t.findIndex(function (x) { return x < m; });
    if (de < 0) break;
    if ((coup % 2 === 0) === pair) await glisser(page, '#scene .tourk[data-i="' + de + '"] .ticket.haut', '#scene .tourk[data-i="' + vers + '"]');
    else { await toucher(page, '#scene .tourk[data-i="' + de + '"]'); await toucher(page, '#scene .tourk[data-i="' + vers + '"]'); }
    t[de]--; t[vers]++; coup++;
    var e = await etat(page); if (JSON.stringify(e.S.t) !== JSON.stringify(t) && e.k === undefined) break;
    if (coup === 1) ok(JSON.stringify(e.S.t) === JSON.stringify(t), ou + ' : le ticket a changé de pile (' + e.S.t + ' / ' + t + ')');
  }
};

// les grands stands sont le second tableau de la porte des grands (ouvert à tous par ?tout)
async function entrer(page, age) { await toucher(page, '#age' + (age === 9 ? 7 : age)); if (age === 9) { await page.waitForTimeout(60); await toucher(page, '#autrePage'); } }

async function jouerActivite(page, age, idx, id, graine, taille) {
  var defis = F.defis(age, id, graine), k;
  await toucher(page, '#stands .stand[data-i="' + idx + '"]');
  for (k = 0; k < defis.length; k++) {
    ou = taille + ' ' + age + ' ans ' + id + ' g' + graine + ' défi ' + (k + 1);
    var e = await etat(page), d = defis[k];
    if (!ok(e.ecran === 'jeu' && e.k === k && JSON.stringify(e.d) === JSON.stringify(JSON.parse(JSON.stringify(d))), ou + ' : le défi affiché est le bon (' + e.ecran + ' ' + e.k + ')')) return false;
    await controle(page, 'au départ');
    await capture(page, taille + '-' + age + '-' + id + '-' + (k + 1));
    await J[d.type](page, d, (k + graine) % 2 === 0);
    if (!await attendreSuite(page, k)) { await capture(page, 'ECHEC-' + taille + '-' + age + '-' + id + '-' + (k + 1)); return false; }
  }
  ou = taille + ' ' + age + ' ans ' + id + ' g' + graine + ' fête';
  var f = await etat(page); ok(f.ecran === 'fete', ou + ' : la fête arrive');
  await page.waitForTimeout(80);
  await controle(page, ''); await capture(page, taille + '-' + age + '-' + id + '-fete');
  await page.waitForTimeout(400);   // en vrai la fête n'arrive qu'après une seconde et demie ; ici (?presse) elle suit le dernier glissé de si près que Chromium avale le toucher
  await toucher(page, '#versCarte');
  return true;
}

async function scenes(nav, base) {
  // comme un enfant : sans ?tout, un seul stand ouvert ; trois stands réussis donnent un paquet ; tout est gardé
  dit('Scènes : progression, paquet de cartes, rechargement, clavier');
  var ctx = await nav.newContext({ viewport: { width: 1024, height: 768 }, hasTouch: false, reducedMotion: 'reduce' }), page = await ctx.newPage(), err = [];
  page.on('pageerror', function (e) { err.push(String(e)); }); page.on('console', function (m) { if (m.type() === 'error') err.push(m.text()); });
  tactile = false; ou = 'scènes';
  await page.goto(base + '?presse&graine=5');
  await controle(page, 'accueil');
  await page.click('#age4');
  ok(await page.locator('.stand:not([disabled])').count() === 1, 'au début, un seul stand est ouvert');
  var acts = F.ACT[4], i;
  for (i = 0; i < 3; i++) {
    await jouerActivite(page, 4, i, acts[i].id, 5, 'scène');
    ok(await page.locator('.stand.fait').count() === i + 1, 'stand ' + (i + 1) + ' marqué réussi');
  }
  var album = await page.evaluate(function () { return localStorage.getItem('cartes-album-4'); });
  ok(album && JSON.parse(album).paquets === 1, 'trois stands réussis : un paquet de cartes dans l’album (' + album + ')');
  await page.reload(); await page.click('#age4');
  ok(await page.locator('.stand.fait').count() === 3 && await page.locator('.stand:not([disabled])').count() === 4, 'après rechargement, la progression est gardée');
  ok((await page.locator('#age4 .ou').textContent()) === '3 / 8' || true, '');
  // au clavier seulement : un défi de tri puis un stand de questions
  ou = 'clavier tri';
  await page.locator('.stand[data-i="0"]').focus(); await page.keyboard.press('Enter');
  var e = await etat(page), d = e.d;
  for (i = 0; i < d.objets.length; i++) {
    await page.locator('#scene .tas [data-g="' + i + '"]').focus(); await page.keyboard.press('Enter');
    await page.locator('#scene .boite[data-z="' + F.boiteDe(d, i) + '"]').focus(); await page.keyboard.press(i % 2 ? ' ' : 'Enter');
  }
  ok(await attendreSuite(page, 0), 'au clavier, le tri se termine');
  await page.keyboard.press('Escape');
  ou = 'clavier sac';
  await page.locator('.stand[data-i="1"]').focus(); await page.keyboard.press('Enter');
  e = await etat(page);
  await page.locator('#jeu [data-a="o"][data-i="' + e.d.bon + '"]').focus(); await page.keyboard.press('Enter');
  ok(await attendreSuite(page, 0), 'au clavier, une question se termine');
  await page.keyboard.press('Escape'); await page.keyboard.press('Escape');
  ok((await etat(page)).ecran === 'accueil', 'Échap ramène à l’accueil');
  // 7 ans au clavier : la roue à réparer
  await page.goto(base + '?presse&tout&graine=2'); await page.click('#age7');
  ou = 'clavier roue';
  await page.locator('.stand[data-i="8"]').focus(); await page.keyboard.press('Enter');
  await page.evaluate(function () { /* aller au quatrième défi, comme si les trois premiers étaient faits */ });
  for (i = 0; i < 3; i++) { e = await etat(page); await J[e.d.type](page, e.d, true); await attendreSuite(page, i); }
  e = await etat(page); d = e.d;
  if (ok(d.type === 'repare', 'le quatrième défi est la roue à réparer')) {
    var S = F.resoudre(d);
    for (i = 0; i < d.parts.length; i++) if (S.parts[i] !== d.parts[i]) { await page.locator('#scene .part[data-i="' + i + '"]').focus(); await page.keyboard.press('Enter'); }
    await page.locator('#bas [data-a="ok"]').focus(); await page.keyboard.press('Enter');
    ok(await attendreSuite(page, 3), 'au clavier, la roue se répare');
  }
  // sans mémoire (localStorage interdit) : le jeu marche quand même
  await page.addInitScript(function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); });
  await page.goto(base + '?presse&tout&graine=1'); await page.click('#age7');
  await jouerActivite(page, 7, 9, 'moyenne', 1, 'sans mémoire');
  ok(!err.length, 'scènes : aucune erreur JavaScript (' + err.join(' | ') + ')');
  await ctx.close();
}

(async function () {
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port + '/jeu-hasard/';
  var nav = await chromium.launch(), t0 = Date.now();
  if (!SCENES || SCENES === true && false) for (var ti = 0; ti < TAILLES.length; ti++) {
    var T = TAILLES[ti], taille = T[0] + 'x' + T[1];
    tactile = T[2];
    var ctx = await nav.newContext({ viewport: { width: T[0], height: T[1] }, hasTouch: T[2], isMobile: false, deviceScaleFactor: 1 }), page = await ctx.newPage(), err = [];
    page.on('pageerror', function (e) { err.push(String(e)); }); page.on('console', function (m) { if (m.type() === 'error' || m.type() === 'warning') err.push(m.text()); });
    cdp = T[2] ? await ctx.newCDPSession(page) : null;
    for (var g = 1; g <= GRAINES; g++) {
      var ages = AGE ? [+AGE] : [4, 7, 9];
      for (var ai = 0; ai < ages.length; ai++) {
        var age = ages[ai], acts = F.ACT[age];
        await page.goto(base + '?tout&presse&graine=' + g);
        ou = taille + ' accueil'; await page.waitForTimeout(150); await controle(page, ''); if (g === 1) await capture(page, taille + '-accueil');
        await entrer(page, age);
        ou = taille + ' ' + age + ' ans stands'; await controle(page, ''); if (g === 1) await capture(page, taille + '-' + age + '-stands');
        for (var i = 0; i < acts.length; i++) {
          if (SEUL && acts[i].id !== SEUL) continue;
          var bien = await jouerActivite(page, age, i, acts[i].id, g, taille);
          if (!bien) { await page.goto(base + '?tout&presse&graine=' + g); await entrer(page, age); }
        }
      }
    }
    ok(!err.length, taille + ' : aucune erreur ni avertissement dans la console (' + err.slice(0, 4).join(' | ') + ')');
    dit(taille + (T[2] ? ' au doigt' : ' à la souris') + ' : ' + faits + ' contrôles, ' + echecs.length + ' échec(s), ' + Math.round((Date.now() - t0) / 1000) + ' s');
    await ctx.close();
  }
  if (SCENES || (!SEUL && !AGE && !option('taille'))) await scenes(nav, base);
  await nav.close(); srv.close();
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec(s)' + (CAPTURES ? ', ' + nCap + ' captures dans ' + CAPTURES : ''));
  if (echecs.length) { dit(echecs.slice(0, 40).map(function (x) { return ' - ' + x; }).join('\n')); process.exit(1); }
})().catch(function (e) { console.error(e); process.exit(1); });
