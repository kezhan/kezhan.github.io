#!/usr/bin/env node
// node outils/jouer.js [--captures dossier] [--age 4] [--seul 3] [--taille 390x844d,1366x768] [--vite 3] [--scenes] [--bavard]
// Joue vraiment à la carte au trésor dans Chromium (Playwright) : les dix îles de chaque âge, toutes leurs étapes,
// au doigt et à la souris, aux quatre tailles d'écran (390x844, 844x390, 1024x768 au doigt, 1366x768 à la souris).
// Les gestes sont de vrais gestes : on touche les cases, on glisse le doigt dans le labyrinthe (une fois sur deux).
// À chaque étape, une erreur volontaire d'abord (le jeu doit aider), puis la bonne réponse.
// Puis les scènes : brevet, paquet de cartes, nouvelles cartes, rechargement, clavier, sans mémoire.
// À chaque écran : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, aucun texte coupé.
// --vite n : les attentes du jeu sont n fois plus courtes. --seul n : une seule île (1 à 10).
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;
var D = require('../grands.js'), C = require('../cartes.js');

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), SEUL = option('seul'), AGE = option('age'), SCENES = option('scenes'), VITE = +(option('vite') || 1), BAVARD = option('bavard');
var TAILLES = [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false]];
if (SCENES === 'seules') TAILLES = [];
else if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var MIN = 44;

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; quoi = String(quoi).slice(0, 500); if (!vrai) { echecs.push(quoi); if (BAVARD) console.log('  ✗ ' + quoi); } return vrai; }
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
// Pas de réseau pour les polices pendant l'essai ; et, avec --vite, des attentes plus courtes.
async function preparer(ctx) {
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  if (VITE > 1) await ctx.addInitScript(function (v) { var t = window.setTimeout; window.setTimeout = function (f, ms) { return t(f, (ms || 0) / v); }; }, VITE);
}


/* ───────── les gestes ───────── */
var tactile = false, cdp = null, ou = '';
async function centre(page, sel) {
  var b = await page.locator(sel).first().boundingBox();
  if (!b) { await capture(page, 'INTROUVABLE'); throw new Error('introuvable : ' + sel + ' (' + ou + ')'); }
  return { x: b.x + b.width / 2, y: b.y + b.height / 2, b: b };
}
async function toucherA(page, x, y) { if (tactile) await page.touchscreen.tap(x, y); else await page.mouse.click(x, y); }
async function toucher(page, sel) {
  var c = await centre(page, sel);
  var dessus = await page.locator(sel).first().evaluate(function (c, a) { var e = document.elementFromPoint(a[0], a[1]); return !!(e && (c === e || c.contains(e) || e.closest('.plateauC, .sceneR') && c.closest('.plateauC, .sceneR'))); }, [c.x, c.y]);
  ok(dessus, ou + ' : ' + sel + ' est recouvert par autre chose');
  await toucherA(page, c.x, c.y);
}
function selCase(c) { return '#feuille .zoneCarte:not(.mini) .c[data-x="' + c[0] + '"][data-y="' + c[1] + '"]'; }
function touCase(page, c) { return toucher(page, selCase(c)); }
// glisser le doigt (ou la souris, bouton tenu) de case en case
async function glisser(page, cases) {
  var pts = [], i, k;
  for (i = 0; i < cases.length; i++) pts.push(await centre(page, selCase(cases[i])));
  if (tactile) {
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: pts[0].x, y: pts[0].y, id: 1 }] });
    for (i = 1; i < pts.length; i++) for (k = 1; k <= 3; k++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: pts[i - 1].x + (pts[i].x - pts[i - 1].x) * k / 3, y: pts[i - 1].y + (pts[i].y - pts[i - 1].y) * k / 3, id: 1 }] });
    await page.waitForTimeout(60);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  } else {
    await page.mouse.move(pts[0].x, pts[0].y); await page.mouse.down();
    for (i = 1; i < pts.length; i++) for (k = 1; k <= 3; k++) await page.mouse.move(pts[i - 1].x + (pts[i].x - pts[i - 1].x) * k / 3, pts[i - 1].y + (pts[i].y - pts[i - 1].y) * k / 3);
    await page.mouse.up();
  }
}
function etat(page) { return page.evaluate(function () { var e = window.Tresor.encours; e.langue = window.Langues && Langues.active ? Langues.langue : 'fr'; e.consigne = document.querySelector('#consigne').textContent.replace(/\u00a0/g, ' '); e.aide = (document.querySelector('#feuille .aide') || {}).textContent || ''; return e; }); }
function compte(page, sel) { return page.locator(sel).count(); }
async function attendreSuite(page, e) {
  try { await page.waitForFunction(function (q) { var t = window.Tresor.encours; return t.trouve || (t.e !== q && t.def) || t.ecran !== 'mission'; }, e, { timeout: 25000 }); return true; }
  catch (x) { var s = await etat(page); ok(false, ou + ' : l’étape ne se termine pas (« ' + s.consigne + ' »)'); return false; }
}

/* ───────── les contrôles d'un écran ───────── */
function pose(page) { return page.waitForFunction(function () { return document.getAnimations().every(function (a) { var t = a.effect && a.effect.getComputedTiming(); return !t || t.iterations === Infinity || a.playState !== 'running'; }); }, null, { timeout: 4000 }).catch(function () {}); }
async function controle(page, quoi) {
  await pose(page);
  var pb = await page.evaluate(function (MIN) {
    var pb = [], W = innerWidth, H = innerHeight, sec = document.querySelector('main > section:not([hidden])'), feuille = document.querySelector('#feuille'), trouve = !document.querySelector('#trouve').hidden;
    function vis(e) { var r = e.getBoundingClientRect(), s = getComputedStyle(e); return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none' && !e.closest('[hidden]'); }
    function nom(e) { return e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') + (e.className && e.className.baseVal === undefined ? '.' + String(e.className).trim().replace(/\s+/g, '.') : ''); }
    function r2(r) { return Math.round(r.left) + ',' + Math.round(r.top) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height); }
    var tous = Array.prototype.slice.call(sec.querySelectorAll('*')).concat(Array.prototype.slice.call(document.querySelectorAll('#barre, #barre *')));
    var fr = feuille.getBoundingClientRect(), mission = sec.id === 'mission';
    tous.forEach(function (e) {
      if (e.ownerSVGElement || e.tagName === 'svg' || !vis(e) || e.closest('.eclat, #decor, #confettis, #sillage')) return;
      if (trouve && feuille.contains(e)) return;   // la carte est sous le trésor trouvé
      var r = e.getBoundingClientRect(), s = getComputedStyle(e);
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors de l’écran : ' + nom(e) + ' ' + r2(r));
      if (mission && feuille.contains(e) && e !== feuille && !e.closest('.pion, .objet, .nordT, .deFace') && (r.left < fr.left - 3 || r.top < fr.top - 3 || r.right > fr.right + 3 || r.bottom > fr.bottom + 3)) pb.push('déborde de la feuille : ' + nom(e) + ' ' + r2(r) + ' / ' + r2(fr));
      var texteA = Array.prototype.some.call(e.childNodes, function (c) { return c.nodeType === 3 && c.textContent.trim(); });
      var lh = parseFloat(s.lineHeight) || parseFloat(s.fontSize) * 1.2, trop = e.scrollHeight - e.clientHeight;
      if (texteA && e.clientWidth > 0 && s.display !== 'inline' && (e.scrollWidth > e.clientWidth + 1 || trop > lh * 0.75 || (trop > 1 && s.overflowY !== 'visible'))) pb.push('texte coupé : ' + nom(e) + ' « ' + e.textContent.slice(0, 40) + ' » ' + e.scrollWidth + '>' + e.clientWidth + ' ' + e.scrollHeight + '>' + e.clientHeight);
      if (texteA && parseFloat(s.fontSize) < 11.5) pb.push('texte trop petit : ' + nom(e) + ' « ' + e.textContent.slice(0, 20) + ' » ' + s.fontSize);
      if (e.matches('button, a, [role=button]') && !e.disabled && s.pointerEvents !== 'none' && ((e.offsetWidth || r.width) < MIN - 0.5 || (e.offsetHeight || r.height) < MIN - 0.5)) pb.push('cible trop petite : ' + nom(e) + ' ' + r2(r));
    });
    // un conteneur qui défile cache une partie du jeu
    [sec, feuille, document.querySelector('.outil'), document.querySelector('#parchemin'), document.querySelector('main')].forEach(function (e) { if (e && vis(e) && (e.scrollHeight > e.clientHeight + 3 || e.scrollWidth > e.clientWidth + 3)) pb.push('contenu plus grand que sa boîte : ' + nom(e) + ' ' + e.scrollWidth + 'x' + e.scrollHeight + ' > ' + e.clientWidth + 'x' + e.clientHeight); });
    if (mission && !trouve) {
      // les cases à toucher : au moins 44 px de côté (ce sont des boutons, déjà contrôlés) ; les cases fixes restent lisibles
      var c = feuille.querySelector('.zoneCarte:not(.mini) .c'); if (c && c.getBoundingClientRect().width < 30) pb.push('cases trop petites pour être lues : ' + r2(c.getBoundingClientRect()));
      var bt = Array.prototype.slice.call(sec.querySelectorAll('button')).filter(vis).map(function (e) { return { e: e, r: e.getBoundingClientRect() }; });
      for (var i = 0; i < bt.length; i++) for (var j = i + 1; j < bt.length; j++) {
        var a = bt[i].r, b = bt[j].r, lx = Math.min(a.right, b.right) - Math.max(a.left, b.left), ly = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top);
        if (lx > 3 && ly > 3) { pb.push('boutons superposés : ' + nom(bt[i].e) + ' ' + r2(a) + ' et ' + nom(bt[j].e) + ' ' + r2(b)); i = bt.length; break; }
      }
      var z = ['#bulle', '#parchemin', '#retour', '#maison', '#son'].map(function (q) { return document.querySelector(q); }).map(function (e) { return { e: e, r: e.getBoundingClientRect() }; });
      for (i = 0; i < z.length; i++) for (j = i + 1; j < z.length; j++) { a = z[i].r; b = z[j].r; if (Math.min(a.right, b.right) - Math.max(a.left, b.left) > 1 && Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top) > 3) pb.push('se chevauchent : ' + nom(z[i].e) + ' ' + r2(a) + ' et ' + nom(z[j].e) + ' ' + r2(b)); }
    }
    return pb.slice(0, 6);
  }, MIN);
  ok(!pb.length, ou + ' ' + quoi + ' : ' + pb.join(' | '));
}
var nCap = 0;
async function capture(page, nom) { if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); await page.screenshot({ path: path.join(CAPTURES, nom + '.png') }); nCap++; } }
async function faute(page, quoi) { ok(await compte(page, '#guideBulle.doute') === 1, ou + ' : après ' + quoi + ', Pistache doit douter'); }

/* ───────── jouer une étape : une erreur d'abord, puis la solution ───────── */
var J = {};
J.ou = async function (page, d) {
  await toucher(page, '#feuille .image >> nth=' + (d.reponse === 0 ? 1 : 0)); await faute(page, 'une mauvaise image');
  await page.waitForTimeout(600 / VITE + 50);
  if (d.choix.length === 2) ok(await compte(page, '#feuille .image.halo') === 1, ou + ' : la bonne image brille');
  await controle(page, 'après erreur');
  await toucher(page, '#feuille .image >> nth=' + d.reponse);
};
J.range = async function (page, d) {
  var faux = ['sur', 'sous', 'gauche', 'entre', 'droite'].filter(function (m) { return m !== d.mot; });
  await toucher(page, '.cachette[data-m="' + faux[0] + '"]'); await faute(page, 'une mauvaise cachette');
  await toucher(page, '.cachette[data-m="' + faux[1] + '"]');
  ok(await compte(page, '.cachette.halo[data-m="' + d.mot + '"]') === 1, ou + ' : la bonne cachette brille après deux erreurs');
  await controle(page, 'après erreur');
  await toucher(page, '.cachette[data-m="' + d.mot + '"]');
};
J.fleches = async function (page, d) {
  await touCase(page, d.depart); await faute(page, 'une mauvaise case');
  for (var i = 1; i < d.chemin.length; i++) await touCase(page, d.chemin[i]);
};
J.plan = async function (page, d) {
  var bon = d.objets.indexOf(d.cible);
  await toucher(page, '#feuille .vueHaut >> nth=' + (bon === 0 ? 1 : 0)); await faute(page, 'un mauvais dessin');
  await page.waitForTimeout(600 / VITE + 50); await controle(page, 'après erreur');
  await toucher(page, '#feuille .vueHaut >> nth=' + bon);
};
J.laby = async function (page, d, pair) {
  var w = d.w, ch = C.route(d.w, d.h, d.depart, d.tresor, function (a, b, k) { return d.ouv[a[1] * w + a[0]] & (1 << k); }), i;
  // trois chocs contre un mur : le début du chemin se dessine
  var mur = [0, 1, 2, 3].filter(function (k) { var v = C.VEC[C.CARD[k]], p = [d.depart[0] + v[0], d.depart[1] + v[1]]; return !(d.ouv[d.depart[1] * w + d.depart[0]] & (1 << k)) && p[0] >= 0 && p[1] >= 0 && p[0] < d.w && p[1] < d.h; })[0];
  if (mur != null) { var v = C.VEC[C.CARD[mur]]; for (i = 0; i < 3; i++) await touCase(page, [d.depart[0] + v[0], d.depart[1] + v[1]]); ok(await compte(page, '#feuille .trace .aide') === 1, ou + ' : après trois chocs, le début du chemin se dessine'); await controle(page, 'après erreur'); }
  if (pair) await glisser(page, ch); else for (i = 1; i < ch.length; i++) await touCase(page, ch[i]);
};
J.chaud = async function (page, d) {
  var loin = d.depart;   // une case loin du trésor
  await touCase(page, loin);
  ok(await compte(page, '#feuille .jauge li.ici') === 1 && await compte(page, selCase(loin) + '.creuse') === 1, ou + ' : après un trou, le thermomètre répond');
  await controle(page, 'après un trou');
  await touCase(page, d.tresor);
};
J.cases = async function (page, d) {
  var faux = [(d.cible[0] + 1) % d.w, d.cible[1]];
  if (d.mode === 'va') { await touCase(page, faux); await faute(page, 'une mauvaise case'); await controle(page, 'après erreur'); await touCase(page, d.cible); return; }
  await toucher(page, '.touchesL >> nth=0 >> button >> nth=' + faux[0]); await toucher(page, '.touchesL >> nth=1 >> button >> nth=' + faux[1]); await toucher(page, '#feuille .valider');
  await faute(page, 'une mauvaise case'); await controle(page, 'après erreur');
  await toucher(page, '.touchesL >> nth=0 >> button >> nth=' + d.cible[0]); await toucher(page, '.touchesL >> nth=1 >> button >> nth=' + d.cible[1]); await toucher(page, '#feuille .valider');
};
J.noeuds = async function (page, d) {
  if (d.mode === 'lis') { await toucher(page, '.reponses.points button >> nth=' + (d.reponse === 0 ? 1 : 0)); await faute(page, 'un mauvais point'); await controle(page, 'après erreur'); await toucher(page, '.reponses.points button >> nth=' + d.reponse); return; }
  var ici = [d.cible[0], d.h - d.cible[1]];
  await touCase(page, [(ici[0] + 1) % (d.w + 1), ici[1]]); await faute(page, 'un mauvais point'); await controle(page, 'après erreur');
  await touCase(page, ici);
};
J.boussole = async function (page, d) {
  await touCase(page, d.chemin[d.chemin.length - 2]); await faute(page, 'une mauvaise case');
  ok(await compte(page, '#feuille .trace .aide') === 1, ou + ' : après une erreur, le début du trajet se dessine'); await controle(page, 'après erreur');
  await touCase(page, d.arrivee);
};
J.legende = async function (page, d) {
  var i;
  if (d.mode === 'trouve') { var autre = d.syms.filter(function (s) { return s.s !== d.sym; })[0]; await touCase(page, [autre.x, autre.y]); await faute(page, 'un mauvais dessin'); await controle(page, 'après erreur'); await touCase(page, d.cible); return; }
  if (d.mode === 'quoi') { i = d.sortes.indexOf(d.sym); await toucher(page, '.legende .entree >> nth=' + (i === 0 ? 1 : 0)); await faute(page, 'une mauvaise réponse'); await controle(page, 'après erreur'); await toucher(page, '.legende .entree >> nth=' + i); return; }
  i = d.choix.indexOf(d.reponse);
  await toucher(page, '.reponses.chiffres button >> nth=' + (i === 0 ? 1 : 0)); await faute(page, 'un mauvais nombre'); await controle(page, 'après erreur');
  await toucher(page, '.reponses.chiffres button >> nth=' + i);
};
function dirs(ch) { var t = []; for (var i = 1; i < ch.length; i++) t.push(ch[i][0] > ch[i - 1][0] ? 'E' : ch[i][0] < ch[i - 1][0] ? 'O' : ch[i][1] > ch[i - 1][1] ? 'S' : 'N'); return t; }
J.coder = async function (page, d) {
  var t = dirs(d.chemin), i;
  // d'abord un message trop court, puis un faux pas : le début juste est gardé
  await toucher(page, '.croixB .d' + t[0]); await toucher(page, '#feuille .valider');
  await page.waitForFunction(function () { return /trop tôt/.test((document.querySelector('#feuille .aide') || {}).textContent || ''); }, null, { timeout: 8000 }).catch(function () {});
  var e = await etat(page); ok(/trop tôt/.test(e.aide), ou + ' : message trop court, le jeu doit le dire (« ' + e.aide + ' »)');
  await controle(page, 'après erreur');
  await page.waitForTimeout(1100 / VITE + 100);
  await toucher(page, '.croixB .d' + t[1]); await toucher(page, '.petitB');
  for (i = 1; i < t.length; i++) await toucher(page, '.croixB .d' + t[i]);
  await controle(page, 'message écrit');
  await toucher(page, '#feuille .valider');
};
J.decoder = async function (page, d) {
  await toucher(page, '.reponses.abc button >> nth=' + (d.reponse === 0 ? 1 : 0)); await faute(page, 'un mauvais chemin'); await controle(page, 'après erreur');
  await toucher(page, '.reponses.abc button >> nth=' + d.reponse);
};
J.echelle = async function (page, d) {
  var i = d.choix.indexOf(d.reponse), faux = d.choix.indexOf(d.carreaux);
  await toucher(page, '.reponses.nombres button >> nth=' + (faux >= 0 && faux !== i ? faux : (i + 1) % 4)); await faute(page, 'un mauvais nombre');
  var e = await etat(page); ok(/Compte les carreaux/.test(e.aide), ou + ' : après une erreur, les carreaux sont numérotés (« ' + e.aide + ' »)');
  await controle(page, 'après erreur');
  await toucher(page, '.reponses.nombres button >> nth=' + i);
};
J.court = async function (page, d, pair) {
  var mur = {}; d.murs.forEach(function (m) { mur[m.x + ',' + m.y] = 1; });
  var ch = C.route(d.w, d.h, d.depart, d.tresor, function (a, b) { return !mur[C.cle(b)]; }), i;
  // un chemin plus long d'abord, s'il en existe un simple à trouver : un détour par une case voisine
  var long = null;
  (function cherche(p, vus, n) {
    if (long || n > d.min + 6) return;
    var c = p[p.length - 1];
    if (c[0] === d.tresor[0] && c[1] === d.tresor[1]) { if (p.length - 1 > d.min) long = p.slice(); return; }
    [[0, 1], [1, 0], [0, -1], [-1, 0]].forEach(function (v) { var q = [c[0] + v[0], c[1] + v[1]], k = q[0] + ',' + q[1]; if (long || q[0] < 0 || q[1] < 0 || q[0] >= d.w || q[1] >= d.h || mur[k] || vus[k]) return; vus[k] = 1; p.push(q); cherche(p, vus, n + 1); p.pop(); delete vus[k]; });
  })([d.depart], (function () { var v = {}; v[d.depart[0] + ',' + d.depart[1]] = 1; return v; })(), 0);
  if (long) {
    for (i = 1; i < long.length; i++) await touCase(page, long[i]);
    var e = await etat(page); ok(/plus court/.test(e.aide), ou + ' : après un chemin trop long, le jeu doit le dire (« ' + e.aide + ' »)');
    await controle(page, 'après erreur');
    await page.waitForTimeout(1700 / VITE + 150);
  }
  if (pair) await glisser(page, ch); else for (i = 1; i < ch.length; i++) await touCase(page, ch[i]);
};
J.pivot = async function (page, d) {
  await touCase(page, d.tresor[0] === d.image[0] && d.tresor[1] === d.image[1] ? [(d.image[0] + 1) % d.n, d.image[1]] : d.tresor); await faute(page, 'une mauvaise case');
  ok(await compte(page, '#feuille .mini .c.vise') === 1, ou + ' : après une erreur, le repère s’allume sur la petite carte'); await controle(page, 'après erreur');
  await touCase(page, d.image);
};
J.chasse = async function (page, d) {
  for (var i = 0; i < d.etapes.length; i++) {
    var c = d.etapes[i].c;
    if (i < 2) { await touCase(page, [(c[0] + 1) % d.w, (c[1] + 1) % d.h]); await faute(page, 'une mauvaise case'); if (i === 1) await controle(page, 'après erreur'); }
    await touCase(page, c);
  }
};

// les énigmes du troisième archipel : une erreur (le jeu explique), puis la bonne case ou la bonne réponse
J.enigme = async function (page, d) {
  if (d.cible) await touCase(page, [d.cible[0] ? d.cible[0] - 1 : 1, d.cible[1]]); else await toucher(page, '#feuille .reponses button >> nth=' + (d.reponse === 0 ? 1 : 0));
  await faute(page, 'une erreur'); var e = await etat(page); e.aide = await page.evaluate(function () { return document.querySelector('#feuille .travail > p.aide').textContent; }); ok(e.aide.length > 10, ou + ' : après une erreur, une explication (« ' + e.aide + ' »)'); await controle(page, 'après erreur');
  if (CAPTURES) await capture(page, 'erreur-' + ou.replace(/\W+/g, '-'));
  if (d.cible) await touCase(page, d.cible); else await toucher(page, '#feuille .reponses button >> nth=' + d.reponse);
};

async function jouerIle(page, age, i, taille) {
  var q = D.missions[age][i];
  for (var e = 0; e < q.etapes.length; e++) {
    ou = taille + ' ' + age + ' ans île ' + (i + 1) + '.' + (e + 1) + ' ' + q.etapes[e].type;
    var s = await etat(page);
    if (!ok(s.ecran === 'mission' && s.i === i && s.e === e && s.def && s.def.type === q.etapes[e].type, ou + ' : l’étape affichée est la bonne (' + s.ecran + ' ' + s.i + '.' + s.e + ')')) return false;
    // en anglais, le message codé a ses propres mots : seule la voie française se compare
    var attendu = q.etapes[e].type === 'message' && s.langue !== 'fr' ? s.def : C.fabriquer(q.etapes[e], C.alea(C.graine(Number(age), i, e, s.graine == null ? s.serie : s.graine)));
    ok(JSON.stringify(attendu) === JSON.stringify(s.def), ou + ' : la carte affichée est celle de la fabrique');
    if (age === '4') ok(s.consigne.length > 10, ou + ' : une consigne (dite à voix haute à 4 ans)');
    await controle(page, 'au départ');
    await capture(page, taille + '-' + age + '-' + (i + 1 < 10 ? '0' : '') + (i + 1) + '-' + (e + 1) + '-' + q.etapes[e].type);
    await (J[s.def.type] || J.enigme)(page, s.def, (i + e) % 2 === 0);
    if (!await attendreSuite(page, e)) { await capture(page, 'ECHEC-' + taille + '-' + age + '-' + (i + 1) + '-' + (e + 1)); return false; }
  }
  ou = taille + ' ' + age + ' ans île ' + (i + 1) + ' trésor';
  ok((await etat(page)).trouve, ou + ' : le trésor apparaît');
  await page.waitForTimeout(700 / VITE + 300);
  await controle(page, ''); await capture(page, taille + '-' + age + '-' + (i + 1 < 10 ? '0' : '') + (i + 1) + '-tresor');
  return true;
}

// À 4 ans on ne lit pas : tout ce qui sert doit être dit, sans couper la phrase d'avant, et se réécouter
async function voix(nav, base) {
  dit('Scène : la voix à 4 ans');
  var ctx = await nav.newContext({ viewport: { width: 1024, height: 768 }, reducedMotion: 'reduce' }); await preparer(ctx);
  await ctx.addInitScript(function () {
    window.__dit = [];
    Object.defineProperty(window, 'speechSynthesis', { value: { getVoices: function () { return []; }, cancel: function () { window.__dit.push('STOP'); }, speak: function (u) { window.__dit.push(u.text); }, addEventListener: function () {} } });
  });
  var page = await ctx.newPage(), s, d, i; tactile = false; ou = 'voix';
  async function lu() { return page.evaluate(function () { var t = window.__dit; window.__dit = []; return t; }); }
  function contient(t, re, quoi) { ok(t.some(function (x) { return re.test(x); }), 'voix : ' + quoi + ' (' + t.join(' | ') + ')'); }
  await page.goto(base); await page.evaluate(function () { localStorage.clear(); localStorage.setItem('jeu-tresor', JSON.stringify({ muet: false, fait: { '4': [0, 1, 1, 1, 1, 1, 1, 1, 1, 1], '7': [] }, serie: { '4': 0, '7': 0 } })); }); await page.reload(); await lu();
  await page.click('.badge[data-age="4"]'); contient(await lu(), /Touche le rond rouge.*numéro 1/, 'la carte des îles dit où toucher');
  await page.click('#redireCarte'); contient(await lu(), /Touche le rond rouge/, 'la carte se réécoute');
  await page.click('.ileB.prochaine'); await page.waitForTimeout(100); contient(await lu(), /^Touche l’image où/, 'la consigne est dite');
  s = await etat(page); i = (s.def.reponse + 1) % s.def.choix.length;
  await page.click('.image >> nth=' + i); d = await lu(); contient(d, /^Ici, .*Cherche/, 'l’erreur est expliquée'); contient(d, /qui brille/, 'l’image qui brille est nommée');
  await page.waitForTimeout(400); await page.click('.image >> nth=' + s.def.reponse); await attendreSuite(page, 0); await page.waitForTimeout(400); d = await lu();
  i = d.findIndex(function (x) { return /^Oui !/.test(x); });
  ok(i >= 0 && d.slice(i + 1).indexOf('STOP') < 0 && d.slice(i + 1).some(function (x) { return /^Touche l’image/.test(x); }), 'voix : la consigne suivante attend la fin du bravo (' + d.join(' | ') + ')');
  for (i = 1; i < 4; i++) { s = await etat(page); await J[s.def.type](page, s.def, false); await attendreSuite(page, i); }
  await page.waitForTimeout(500); contient(await lu(), /coquillage.*Touche le rond vert/, 'le trésor et le rond vert sont nommés');
  await page.click('#redireChute'); contient(await lu(), /coquillage/, 'le trésor se réécoute');
  await page.click('#suite'); await page.waitForTimeout(500); d = await lu(); contient(d, /mousse des sables.*Touche le bouton jaune/, 'le brevet nomme le bouton du paquet');
  await page.click('#redireFin'); contient(await lu(), /mousse des sables/, 'le brevet se réécoute');
  await page.click('#son'); ok((await lu()).indexOf('STOP') >= 0, 'voix : couper le son fait taire la voix');
  await page.click('#redireFin'); ok(!(await lu()).some(function (x) { return x !== 'STOP'; }), 'voix : son coupé, rien n’est dit');
  await ctx.close();
}

async function scenes(nav, base) {
  await voix(nav, base);
  dit('Scènes : brevet, paquet de cartes, nouvelles cartes, rechargement, clavier, sans mémoire');
  var ctx = await nav.newContext({ viewport: { width: 1024, height: 768 }, hasTouch: false, reducedMotion: 'reduce' }); await preparer(ctx);
  var page = await ctx.newPage(), err = [], i;
  page.on('pageerror', function (e) { err.push(String(e)); }); page.on('console', function (m) { if (m.type() === 'error' && !/ERR_FAILED/.test(m.text())) err.push(m.text()); });
  tactile = false; ou = 'scènes';
  // neuf îles déjà faites : la dixième donne le brevet et un paquet
  await page.goto(base); await page.evaluate(function () { localStorage.clear(); localStorage.setItem('jeu-tresor', JSON.stringify({ muet: false, fait: { '4': [1, 1, 1, 1, 1, 1, 1, 1, 1], '7': [] }, serie: { '4': 0, '7': 0 } })); });
  await page.reload(); await page.click('.badge[data-age="4"]');
  ok(await compte(page, '.ileB.ok') === 9 && await compte(page, '.ileB.prochaine') === 1, 'la progression enregistrée (ancien format) est relue : neuf îles faites');
  await page.click('.ileB.prochaine'); await jouerIle(page, '4', 9, 'scène');
  await page.click('#suite');
  var s = await etat(page); ok(s.ecran === 'fin', 'dix îles faites : le brevet');
  ou = 'brevet'; await page.waitForTimeout(400); await controle(page, ''); await capture(page, 'scene-brevet');
  var album = await page.evaluate(function () { return localStorage.getItem('cartes-album-4'); });
  ok(album && JSON.parse(album).paquets === 1 && Object.keys(JSON.parse(album).recus)[0].indexOf('jeu-tresor-4-') === 0, 'un paquet de cartes dans l’album, avec sa raison (' + album + ')');
  ok(await page.locator('#paquet').isVisible(), 'le lien vers le paquet est affiché');
  await page.click('#rejouer');
  s = await etat(page); ok(s.ecran === 'tableau' && s.serie === 1 && await compte(page, '.ileB.ok') === 0, 'Nouvelles cartes : une nouvelle série, tout est à refaire');
  await page.reload(); await page.click('.badge[data-age="4"]');
  s = await etat(page); ok(s.serie === 1, 'après rechargement, la série est gardée');
  // au clavier : les flèches (île 2), puis une case au clavier à 7 ans
  ou = 'clavier flèches';
  await page.locator('.ileB >> nth=1').focus(); await page.keyboard.press('Enter');
  s = await etat(page);
  for (i = 0; i < s.def.dirs.length; i++) await page.keyboard.press({ N: 'ArrowUp', E: 'ArrowRight', S: 'ArrowDown', O: 'ArrowLeft' }[s.def.dirs[i]]);
  ok(await attendreSuite(page, 0), 'au clavier, les flèches se suivent');
  await page.click('#maison'); await page.click('.ileB >> nth=1');
  await page.waitForFunction(function () { return window.Tresor.encours.def; });
  var avant = JSON.stringify((await etat(page)).def.dirs);
  await jouerIle(page, '4', 1, 'scène'); ou = 'rejeu';
  await page.click('#maison'); await page.click('.ileB >> nth=1');
  await page.waitForFunction(function () { return window.Tresor.encours.def; });
  ok(JSON.stringify((await etat(page)).def.dirs) !== avant, 'une île rejouée donne une autre carte');
  await page.reload(); await page.click('.badge[data-age="4"]'); await page.click('.ileB >> nth=1');
  await page.waitForFunction(function () { return window.Tresor.encours.def; });
  ok(JSON.stringify((await etat(page)).def.dirs) !== avant, 'et encore après rechargement');
  await page.click('#maison'); await page.click('#maison');
  ok((await etat(page)).ecran === 'accueil', 'la maison ramène à l’accueil');
  await page.click('.badge[data-age="7"]');
  ou = 'clavier cases';
  await page.locator('.ileB >> nth=0').focus(); await page.keyboard.press('Enter');
  s = await etat(page);
  await page.locator(selCase(s.def.cible)).focus(); await page.keyboard.press('Enter');
  ok(await attendreSuite(page, 0), 'au clavier, une case se choisit');
  // le son coupé reste coupé
  await page.click('#son'); await page.reload();
  ok(await compte(page, '#son[aria-pressed="true"]') === 1, 'le son coupé est gardé après rechargement');
  // sans mémoire
  await page.addInitScript(function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); });
  await page.goto(base); await page.click('.badge[data-age="7"]'); await page.click('.ileB >> nth=2');
  await jouerIle(page, '7', 2, 'sans mémoire');
  ok(!err.length, 'scènes : aucune erreur JavaScript (' + err.join(' | ') + ')');
  await ctx.close();
}

async function uneTaille(nav, base, T) {
  var taille = T[0] + 'x' + T[1], t0 = Date.now();
  var ctx = await nav.newContext({ viewport: { width: T[0], height: T[1] }, hasTouch: T[2], isMobile: false, deviceScaleFactor: 1 }); await preparer(ctx);
  var page = await ctx.newPage(), err = [];
  page.on('pageerror', function (e) { err.push(String(e)); }); page.on('console', function (m) { if ((m.type() === 'error' || m.type() === 'warning') && !/ERR_FAILED/.test(m.text())) err.push(m.text()); });
  tactile = T[2]; cdp = T[2] ? await ctx.newCDPSession(page) : null;
  var ages = AGE ? [String(AGE)] : ['4', '7', '9'];
  // la porte des plus grands mène au troisième archipel par « Plus difficile », une fois le deuxième fini
  async function entrer(age) {
    if (age !== '9') { await toucher(page, '.badge[data-age="' + age + '"]'); return; }
    await page.evaluate(function () { var m = JSON.parse(localStorage.getItem('jeu-tresor') || '{"muet":false,"fait":{},"serie":{}}'); m.serie['7'] = 1; localStorage.setItem('jeu-tresor', JSON.stringify(m)); }); await page.reload();
    await toucher(page, '.badge[data-age="7"]'); await toucher(page, '#plusDifficile');
  }
  for (var ai = 0; ai < ages.length; ai++) {
    var age = ages[ai];
    await page.goto(base); await page.evaluate(function () { localStorage.clear(); }); await page.goto(base);
    ou = taille + ' accueil'; await page.waitForTimeout(300); await controle(page, ''); await capture(page, taille + '-accueil');
    await entrer(age);
    ou = taille + ' ' + age + ' ans îles'; await page.waitForTimeout(900); await controle(page, ''); await capture(page, taille + '-' + age + '-iles');
    for (var i = 0; i < 10; i++) {
      if (SEUL && +SEUL !== i + 1) continue;
      var bien = false;
      await toucher(page, '.ileB >> nth=' + i);
      try { bien = await jouerIle(page, age, i, taille); } catch (x) { ok(false, ou + ' : ' + x.message.split('\n')[0]); }
      if (!bien) { await page.goto(base); await entrer(age); continue; }
      if (SEUL || i === 4) { await toucher(page, '#maison'); if (i === 4) { ou = taille + ' ' + age + ' ans îles à moitié'; await page.waitForTimeout(900); await controle(page, ''); await capture(page, taille + '-' + age + '-iles-moitie'); } }
      else { await toucher(page, '#suite'); if (i < 9) await toucher(page, '#maison'); }
    }
    if (!SEUL) { ou = taille + ' ' + age + ' ans brevet'; ok((await etat(page)).ecran === 'fin', ou + ' : le brevet arrive'); await page.waitForTimeout(600); await controle(page, ''); await capture(page, taille + '-' + age + '-brevet'); }
  }
  ok(!err.length, taille + ' : aucune erreur ni avertissement dans la console (' + err.slice(0, 4).join(' | ') + ')');
  dit(taille + (T[2] ? ' au doigt' : ' à la souris') + ' : ' + faits + ' contrôles, ' + echecs.length + ' échec(s), ' + Math.round((Date.now() - t0) / 1000) + ' s');
  await ctx.close();
}

(async function () {
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port + '/jeu-tresor/';
  var nav = await chromium.launch();
  if (SCENES !== true) for (var ti = 0; ti < TAILLES.length; ti++) await uneTaille(nav, base, TAILLES[ti]);
  if (SCENES || (!SEUL && !AGE && !option('taille'))) await scenes(nav, base);
  await nav.close(); srv.close();
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec(s)' + (CAPTURES ? ', ' + nCap + ' captures dans ' + CAPTURES : ''));
  if (echecs.length) {   // un résumé : chaque sorte de défaut une fois, avec le nombre de fois et un exemple
    var sortes = {};
    echecs.forEach(function (x) { x.split(' | ').forEach(function (m, i) { var c = (i ? m : m.replace(/^.*? : /, '')).replace(/\d+/g, 'n').slice(0, 70); (sortes[c] = sortes[c] || { n: 0, ex: x.split(' : ')[0] + ' → ' + m.slice(0, 220) }).n++; }); });
    Object.keys(sortes).sort(function (a, b) { return sortes[b].n - sortes[a].n; }).slice(0, 40).forEach(function (c) { dit(' - ' + sortes[c].n + ' × ' + sortes[c].ex); });
    process.exit(1);
  }
})().catch(function (e) { console.error(e); process.exit(1); });
