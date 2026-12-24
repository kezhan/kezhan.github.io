#!/usr/bin/env node
// node outils/jouer.js [--vite] [--captures dossier] [--seul activité] [--age 4] [--taille 390x844d,1366x768] [--lent]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les activités, aux deux âges, de la première à la dernière manche,
// au doigt (toucher, et glisser) et à la souris (glisser), aux quatre tailles d'écran, puis au clavier.
// À chaque manche : une erreur volontaire d'abord, puis la bonne réponse. Et à chaque étape : aucune erreur JavaScript,
// cibles tactiles >= 44 px, rien hors de l'écran, rien qui se chevauche, aucun texte coupé. Puis les pannes
// (mémoire abîmée ou interdite, pas de paquet.js, pas de voix, moins de mouvement, écran qu'on tourne en pleine manche).
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), VITE = !!option('vite'), SEUL = option('seul'), AGE = option('age'), LENT = !!option('lent');
var TAILLES = VITE ? [[1024, 768, true]] : [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false]];
if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var MIN = 44;

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; quoi = String(quoi).slice(0, 500); if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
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

async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || [1024, 768, false];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: o.dpr || 1, hasTouch: !!t[2], reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  if (process.env.DBG) { page.on('console', function (m) { console.log('   C ' + m.text()); }); await page.addInitScript(function () { ['pointerdown', 'pointermove', 'pointerup', 'pointercancel', 'click'].forEach(function (t) { document.addEventListener(t, function (e) { console.log(t + ' ' + Math.round(e.clientX) + ',' + Math.round(e.clientY) + ' ' + (e.target.closest && e.target.closest('[data-p],[data-z]') ? (e.target.closest('[data-p],[data-z]').dataset.p || 'Z' + e.target.closest('[data-p],[data-z]').dataset.z) : e.target.tagName)); }, true); }); }); }
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !(o.sansPaquet && /Failed to load resource/.test(m.text()))) erreurs.push('console.error : ' + m.text()); });
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });      // pas de réseau pendant les essais
  if (o.sansPaquet) await page.route(/paquet\.js/, function (r) { r.abort(); });
  if (o.init) await page.addInitScript(o.init);
  if (!LENT) await page.addInitScript(function () { addEventListener('DOMContentLoaded', function () { var s = document.createElement('style'); s.textContent = '*,*::before,*::after{animation:none!important;transition:none!important}.eclat{display:none}'; document.head.appendChild(s); }); });   // on mesure des écrans au repos
  if (o.memo !== undefined) await page.addInitScript(function (m) { if (!sessionStorage.getItem('pose')) { localStorage.setItem('maison-v1', m); sessionStorage.setItem('pose', '1'); } }, o.memo);
  await page.goto(base + '/jeu-maison/index.html?' + (o.requete === undefined ? 'tout&graine=' + (o.graine || 1) + (LENT ? '' : '&presse') : o.requete));
  page.erreurs = erreurs; page.doigt = !!t[2]; page.nom = t[0] + 'x' + t[1] + (t[2] ? ' doigt' : ' souris');
  if (t[2]) page.cdp = await ctx.newCDPSession(page);
  return page;
}
function attendre(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
async function toucher(page, x, y) { if (page.doigt) await page.touchscreen.tap(x, y); else await page.mouse.click(x, y); }
async function centre(page, sel) {
  return page.evaluate(function (s) { var e = document.querySelector(s); if (!e) return null; var r = e.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, sel);
}
async function touche(page, sel) { var c = await centre(page, sel); if (!c) { ok(false, page.nom + ' : introuvable ' + sel); return false; } await toucher(page, c.x, c.y); return true; }
// glisser pour de vrai : à la souris, ou au doigt (événements tactiles envoyés au navigateur)
async function glisser(page, a, b) {
  var i, n = 7;
  if (page.doigt) {
    await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }] });
    for (i = 1; i <= n; i++) await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x + (b.x - a.x) * i / n, y: a.y + (b.y - a.y) * i / n, id: 1 }] });
    await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  } else {
    await page.mouse.move(a.x, a.y); await page.mouse.down();
    for (i = 1; i <= n; i++) await page.mouse.move(a.x + (b.x - a.x) * i / n, a.y + (b.y - a.y) * i / n);
    await page.mouse.up();
  }
}
async function glisseSel(page, s1, s2) { var a = await centre(page, s1), b = await centre(page, s2); if (!a || !b) { ok(false, page.nom + ' : glisser impossible ' + s1 + ' -> ' + s2); return; } await glisser(page, a, b); }
function etat(page) { return page.evaluate(function () { var j = window.Maison.jeu; return { ecran: document.body.dataset.ecran, i: j.i, t: j.d && j.d.t, forme: j.d && j.d.forme, gagnee: j.gagnee, erreurs: j.erreurs, cls: document.getElementById('texte').className, texte: document.getElementById('texte').textContent }; }); }
function solution(page) { return page.evaluate(function () { return window.Maison.solution(); }); }

// la mise en page : rien hors de l'écran, pas de texte coupé, cibles assez grandes, pas de chevauchement
async function regarder(page, ou) {
  var soucis = await page.evaluate(function (MIN) {
    var r = [], W = innerWidth, H = innerHeight, ecran = document.body.dataset.ecran;
    function vu(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && s.display !== 'none' && +s.opacity > 0.05; }
    function nom(e) { return (e.tagName || '').toLowerCase() + (e.id ? '#' + e.id : '') + (e.className && e.className.baseVal === undefined ? '.' + String(e.className).trim().replace(/\s+/g, '.') : '') + (e.dataset && (e.dataset.p || e.dataset.z || e.dataset.id) ? '[' + (e.dataset.p || e.dataset.z || e.dataset.id) + ']' : ''); }
    var racine = document.getElementById(ecran), tous = [].slice.call(racine.querySelectorAll('*')).concat([].slice.call(document.querySelectorAll('#barre *')));
    tous.forEach(function (e) {
      if (!vu(e) || e.closest('.eclat') || e.closest('.vol')) return;
      if (e.closest('svg') && e.tagName.toLowerCase() !== 'svg' && !e.matches('.rond, .poignee')) return;
      var b = e.getBoundingClientRect();
      if (b.width < 1 || b.height < 1) { if (e.matches('.piece, .zone, .option, .brin, .pot, .tuile, .cran, .im')) r.push('taille nulle : ' + nom(e)); return; }
      if (e.closest('.liste-defis') && !e.matches('.liste-defis')) return;                    // la seule liste qui défile
      if (b.left < -1.5 || b.top < -1.5 || b.right > W + 1.5 || b.bottom > H + 1.5) r.push('hors écran : ' + nom(e) + ' ' + Math.round(b.left) + ',' + Math.round(b.top) + ' ' + Math.round(b.right) + ',' + Math.round(b.bottom));
      // texte coupé : la boîte du texte déborde de son contenant, ou son contenu dépasse
      var aTexte = [].some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.textContent.trim(); });
      if (aTexte && e.tagName.toLowerCase() !== 'text') {
        if (e.scrollWidth > e.clientWidth + 1.5 || e.scrollHeight > e.clientHeight + 2.5) { if (!(e.id === 'titre')) r.push('texte coupé : ' + nom(e) + ' « ' + e.textContent.trim().slice(0, 30) + ' » ' + e.scrollWidth + '>' + e.clientWidth + ' ou ' + e.scrollHeight + '>' + e.clientHeight); }
        var carte = e.parentElement && e.parentElement.closest('.piece, .zone, .option, .brin, .pot, .pan, .mission, .porte, .defi, .btn, .cran, .carton, .carnet, .rayon');
        if (carte) { var c = carte.getBoundingClientRect(); if (b.left < c.left - 1.5 || b.right > c.right + 1.5 || b.top < c.top - 1.5 || b.bottom > c.bottom + 1.5) r.push('texte qui sort de sa carte : ' + nom(e) + ' « ' + e.textContent.trim().slice(0, 30) + ' » dans ' + nom(carte)); }
      }
      if (e.matches('button, a, [role="button"]') && !e.disabled && !e.matches('.pose') && (b.width < MIN - 0.5 || b.height < MIN - 0.5)) r.push('cible trop petite : ' + nom(e) + ' ' + Math.round(b.width) + 'x' + Math.round(b.height));
      if (e.matches('.im') && (b.width < 14 || b.height < 14)) r.push('dessin minuscule : ' + nom(e) + ' dans ' + nom(e.parentElement) + ' ' + Math.round(b.width) + 'x' + Math.round(b.height));
    });
    // les contenus restent dans leur boîte, et les boîtes ne se chevauchent pas
    function boite(e) { return e.getBoundingClientRect(); }
    function croise(a, b, tol) { return a.left < b.right - tol && b.left < a.right - tol && a.top < b.bottom - tol && b.top < a.bottom - tol; }
    function entre(sel, tol, parent) {
      var l = [].slice.call((parent || document).querySelectorAll(sel)).filter(vu), i, j;
      for (i = 0; i < l.length; i++) for (j = i + 1; j < l.length; j++) if (!l[i].contains(l[j]) && !l[j].contains(l[i]) && croise(boite(l[i]), boite(l[j]), tol)) r.push('chevauchement : ' + nom(l[i]) + ' et ' + nom(l[j]));
    }
    if (ecran === 'jeu') {
      entre('#consigne, #scene, #bas', 1); entre('#scene > *', 1); entre('#bas > *', 1);
      entre('.reserve > .piece', 1); entre('.zones > .zone, .plan > .zone', 1); entre('.set', 1); entre('.nappe > .zone', 2); entre('.tas > .brin', 1); entre('.col .brin', 1); entre('.pot', 1); entre('.option', 1); entre('.tuile', 1); entre('.panneaux > .pan', 1); entre('.reglage', 1); entre('.dedans > .piece', 1);
      ['#scene', '#bas'].forEach(function (s) {
        var p = document.querySelector(s); if (!vu(p)) return; var pb = boite(p);
        [].forEach.call(p.querySelectorAll('.piece, .zone, .pan, .option, .brin, .pot, .tuile, .cran, .btn, .set, svg.geste, .papier, .reserve'), function (e) {
          if (!vu(e)) return; var b = boite(e);
          if (b.left < pb.left - 3 || b.right > pb.right + 3 || b.top < pb.top - 3 || b.bottom > pb.bottom + 3) r.push('sort de ' + s + ' : ' + nom(e) + ' ' + Math.round(b.left - pb.left) + ',' + Math.round(b.top - pb.top) + ' / ' + Math.round(pb.right - b.right) + ',' + Math.round(pb.bottom - b.bottom));
        });
      });
    } else { entre('.mission', 1); entre('.porte, .enseigne, .portes .chef', 1); entre('.carton > *', 1); entre('.fronton > *', 1); entre('#foyer > *', 1); entre('.defi', 1); entre('.carnet > *', 1); }
    if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1) r.push('la page défile : ' + document.documentElement.scrollWidth + 'x' + document.documentElement.scrollHeight);
    return r.filter(function (x, i) { return r.indexOf(x) === i; }).slice(0, 12);
  }, MIN);
  soucis.forEach(function (s) { ok(false, page.nom + ' ' + ou + ' : ' + s); });
  ok(page.erreurs.length === 0, page.nom + ' ' + ou + ' : ' + page.erreurs.join(' | ')); page.erreurs.length = 0;
  faits++;
}
var numero = 0;
async function capture(page, nom) { if (!CAPTURES) return; fs.mkdirSync(CAPTURES, { recursive: true }); await page.screenshot({ path: path.join(CAPTURES, nom.replace(/[^a-z0-9_-]+/gi, '_') + '.png') }); numero++; }

// poser une pièce : en glissant, ou en touchant la pièce puis la zone (on alterne)
var bascule = 0;
async function poser(page, p, z, commentForce) {
  var sp = '.piece[data-p="' + p + '"]', sz = z ? '.zone[data-z="' + z + '"]' : '.reserve';
  var comment = commentForce || (bascule++ % 2 ? 'glisse' : 'touche');
  if (comment === 'glisse') await glisseSel(page, sp, sz); else { await touche(page, sp); await attendre(30); await touche(page, sz); }
  await attendre(LENT ? 500 : 60);
  if (process.env.DBG) console.log('   pose', p, z, comment, await page.evaluate(function () { var S = window.Maison.jeu.S; return JSON.stringify(S.place) + ' choisi=' + S.choisi + ' ' + document.getElementById('texte').textContent.slice(0, 40); }));
}

// une manche : une erreur exprès, puis la bonne réponse
async function jouerManche(page, ou, sansErreur) {
  var e = await etat(page), s = await solution(page), avant = e.erreurs, i, k, tours = 0;
  if (e.t === 'choix') {
    if (!sansErreur && s.faux.length) { await touche(page, '.option[data-k="' + s.faux[0] + '"]'); await attendre(60); e = await etat(page); ok(e.erreurs === avant + 1 && e.cls === 'aide' && !e.gagnee, ou + ' : une mauvaise réponse doit être refusée avec une aide'); }
    await touche(page, '.option[data-k="' + s.bon[0] + '"]');
  } else if (e.t === 'depose' && s.direct) {
    if (!sansErreur) {
      var mal = s.pieges.length ? [s.pieges[0], await page.evaluate(function () { return window.Maison.jeu.d.zones[0].id; })] : s.faux;
      if (mal) { await poser(page, mal[0], mal[1]); e = await etat(page); ok(e.erreurs === avant + 1 && e.cls === 'aide', ou + ' : une pièce mal posée (' + mal + ') doit être refusée avec une aide (' + e.cls + ' ' + e.texte + ')'); await regarder(page, ou + ' après erreur'); }
    }
    while (tours++ < 30) {
      s = await solution(page); if (!s.poses.length) break;
      await poser(page, s.poses[0][0], s.poses[0][1]);
      var s2 = await solution(page); e = await etat(page);
      if (!e.gagnee && s2.poses.length >= s.poses.length) { ok(false, ou + ' : la pose ' + s.poses[0] + ' n’a pas marché (' + e.texte + ')'); break; }
      if (tours === 2) await regarder(page, ou + ' en cours');
    }
  } else if (e.t === 'depose') {
    if (!sansErreur) { await touche(page, '#valider'); await attendre(60); e = await etat(page); ok(e.erreurs === avant + 1 && e.cls === 'aide', ou + ' : valider trop tôt doit être refusé'); }
    ok(!!s.place, ou + ' : pas de solution trouvée');
    var ids = Object.keys(s.place || {});
    if (!sansErreur && ids.length > 1 && e.forme === 'cases') {            // deux cartes échangées, puis on valide : elles doivent revenir
      await poser(page, ids[0], s.place[ids[1]]); await poser(page, ids[1], s.place[ids[0]]);
      for (i = 2; i < ids.length; i++) await poser(page, ids[i], s.place[ids[i]]);
      await regarder(page, ou + ' cases pleines');
      await touche(page, '#valider'); await attendre(80); e = await etat(page); ok(!e.gagnee && e.cls === 'aide', ou + ' : un ordre faux doit être refusé');
      var ici = (await solution(page)).ici; ok(!ici[ids[0]] && !ici[ids[1]], ou + ' : les cartes fautives reviennent dans la réserve');
    }
    for (i = 0; i < ids.length; i++) { var cur = (await solution(page)).ici; if (cur[ids[i]] !== s.place[ids[i]]) { if (s.place[ids[i]]) await poser(page, ids[i], s.place[ids[i]]); else if (cur[ids[i]]) await poser(page, ids[i], ''); } }
    await regarder(page, ou + ' tout posé');
    await capture(page, page.nom + '-' + ou + '-pose');
    await touche(page, '#valider');
  } else if (e.t === 'relier') {
    function brin(id) { return '.brin[data-id="' + id + '"]'; }
    if (!sansErreur && s.faux) { await touche(page, brin(s.faux[0])); await touche(page, brin(s.faux[1])); await attendre(60); e = await etat(page); ok(e.erreurs === avant + 1 && e.cls === 'aide', ou + ' : une mauvaise paire doit être refusée'); }
    for (i = 0; i < s.paires.length; i++) {
      if (i % 2) await glisseSel(page, brin(s.paires[i][0]), brin(s.paires[i][1])); else { await touche(page, brin(s.paires[i][0])); await touche(page, brin(s.paires[i][1])); }
      await attendre(50);
    }
  } else if (e.t === 'dose') {
    if (!sansErreur) {
      await touche(page, '#valider'); await attendre(60); e = await etat(page); ok(e.erreurs === avant + 1 && e.cls === 'aide', ou + ' : valider sans rien donner doit être refusé');
      for (k = 0; k <= s.pots[0].max; k++) await touche(page, '.pot[data-id="' + s.pots[0].id + '"]');
      e = await etat(page); ok(e.erreurs === avant + 2, ou + ' : trop verser doit déborder'); s = await solution(page); ok(s.pots[0].n === 0, ou + ' : le pot qui déborde est vidé');
      await touche(page, '.pot[data-id="' + s.pots[0].id + '"]'); for (k = 0; k < s.pots[0].besoin; k++) await touche(page, '.pot[data-id="' + s.pots[0].id + '"]');
      if (s.pots[0].besoin + 1 <= s.pots[0].max) { await touche(page, '#valider'); await attendre(60); s = await solution(page); ok(s.pots[0].n === 0, ou + ' : une dose en trop est refusée à la validation'); }
    }
    s = await solution(page);
    for (i = 0; i < s.pots.length; i++) for (k = s.pots[i].n; k < s.pots[i].besoin; k++) await touche(page, '.pot[data-id="' + s.pots[i].id + '"]');
    await regarder(page, ou + ' doses données');
    await touche(page, '#valider');
  } else if (e.t === 'geste') {
    while (tours++ < 12) {
      s = await solution(page); if (s.fini) break;
      var de = { x: s.de[0], y: s.de[1] }, vers = { x: s.vers[0], y: s.vers[1] };
      if (!sansErreur && s.faux.length) {
        avant = (await etat(page)).erreurs;
        if (tours % 2) await glisser(page, de, { x: s.faux[0][0], y: s.faux[0][1] }); else await toucher(page, s.faux[0][0], s.faux[0][1]);
        await attendre(60); e = await etat(page); ok(e.erreurs === avant + 1, ou + ' étape ' + s.k + ' : le mauvais rond doit être refusé');
        s = await solution(page); de = { x: s.de[0], y: s.de[1] }; vers = { x: s.vers[0], y: s.vers[1] };
      }
      if (!sansErreur && tours === 1) { await glisser(page, de, { x: (de.x + vers.x) / 2, y: (de.y + vers.y) / 2 }); await attendre(40); var s3 = await solution(page); ok(s3.k === s.k && Math.abs(s3.de[0] - s.de[0]) < 2, ou + ' : lâché à mi-chemin, le bout revient à sa place'); }
      if (tours % 3 === 2) await toucher(page, vers.x, vers.y); else await glisser(page, de, vers);
      await attendre(80);
      var apres = await solution(page); if (!apres.fini && apres.k === s.k) { ok(false, ou + ' : l’étape ' + s.k + ' ne passe pas'); break; }
      if (tours === 2) { await regarder(page, ou + ' étape 2'); await capture(page, page.nom + '-' + ou + '-etape'); }
    }
  } else if (e.t === 'reglage') {
    if (!sansErreur) { await touche(page, '#valider'); await attendre(40); e = await etat(page); ok(e.cls === 'info' && !e.gagnee, ou + ' : valider sans régler rappelle le bouton manquant'); }
    function cran(b, o) { return '.cran[data-b="' + b + '"][data-o="' + o + '"]'; }
    var fautif = s.boutons.filter(function (b) { return b.faux.length; })[0];
    if (!sansErreur && fautif) {
      for (i = 0; i < s.boutons.length; i++) await touche(page, cran(s.boutons[i].id, s.boutons[i] === fautif ? fautif.faux[0] : s.boutons[i].bons[0]));
      await touche(page, '#valider'); await attendre(60); e = await etat(page); ok(e.erreurs === avant + 1 && e.cls === 'aide', ou + ' : un mauvais réglage doit être refusé');
    }
    for (i = 0; i < s.boutons.length; i++) await touche(page, cran(s.boutons[i].id, s.boutons[i].bons[s.boutons[i].bons.length - 1]));
    await touche(page, '#valider');
  } else if (e.t === 'phrase') {
    function tuile(id) { return '.tuile[data-id="' + id + '"]'; }
    if (!sansErreur) {
      await touche(page, '#valider'); await attendre(40);
      await touche(page, tuile(s.ordre[0])); await touche(page, tuile(s.ordre[2])); await touche(page, tuile(s.ordre[1]));
      await touche(page, '#valider'); await attendre(60); e = await etat(page); ok(e.erreurs === avant + 1 && e.cls === 'aide', ou + ' : une phrase dans le désordre doit être refusée');
      s = await solution(page); ok(s.ligne.length === 1 && s.ligne[0] === s.ordre[0], ou + ' : le bon début reste, la suite revient');
      await touche(page, tuile(s.ordre[0])); s = await solution(page); ok(s.ligne.length === 0, ou + ' : toucher une étiquette posée la retire');
    }
    s = await solution(page);
    for (i = s.ligne.length; i < s.ordre.length; i++) await touche(page, tuile(s.ordre[i]));
    await regarder(page, ou + ' phrase écrite');
    await touche(page, '#valider');
  } else ok(false, ou + ' : sorte inconnue ' + e.t);
  await attendre(LENT ? 600 : 90);
  e = await etat(page);
  ok(e.gagnee && e.cls === 'su', ou + ' : la manche devrait être gagnée (' + e.t + ', « ' + e.texte + ' »)');
  return e.gagnee;
}

async function jouerActivite(page, age, k, m, o) {
  o = o || {};
  var ou0 = age + ' ans ' + m.id, i, e;
  await page.evaluate(function () { if (document.body.dataset.ecran !== 'accueil') document.getElementById('maison').click(); });
  e = await etat(page); if (e.ecran !== 'accueil') await touche(page, '#maison');
  await touche(page, '#age' + age); await attendre(60);
  if (k === 0 && !o.sansRegard) { await regarder(page, age + ' ans maison'); await capture(page, page.nom + '-' + age + '-maison'); }
  await touche(page, '.mission[data-i="' + k + '"]'); await attendre(80);
  for (i = 0; i < m.manches; i++) {
    var ou = ou0 + ' manche ' + (i + 1);
    e = await etat(page);
    if (!ok(e.ecran === 'jeu' && e.i === i, ou + ' : on devrait être à la manche ' + (i + 1) + ' (écran ' + e.ecran + ', manche ' + (e.i + 1) + ')')) return false;
    await attendre(LENT ? 400 : 90);
    await regarder(page, ou + ' début'); await capture(page, page.nom + '-' + ou);
    if (!(await jouerManche(page, page.nom + ' ' + ou, o.sansErreur))) { await capture(page, 'ECHEC-' + page.nom + '-' + ou); return false; }
    await regarder(page, ou + ' gagnée');
    if (i === 0) await capture(page, page.nom + '-' + ou + '-gagnee');
    await touche(page, '#suite'); await attendre(100);
  }
  e = await etat(page);
  ok(e.ecran === 'fete', page.nom + ' ' + ou0 + ' : la fête après la dernière manche');
  await attendre(LENT ? 900 : 120);
  await regarder(page, ou0 + ' fête'); await capture(page, page.nom + '-' + ou0 + '-fete');
  return true;
}

(async function () {
  var serveur = await servir(), base = 'http://127.0.0.1:' + serveur.address().port, nav = await chromium.launch();
  var M = require('../donnees.js');
  var liste = { 4: M.MISSIONS[4].map(function (m) { return { id: m.id, manches: m.manches.length }; }), 7: M.MISSIONS[7].map(function (m) { return { id: m.id, manches: m.manches.length }; }) };
  var ages = AGE ? [+AGE] : [4, 7], t, a, k, page;
  for (t = 0; t < TAILLES.length; t++) {
    page = await ouvrir(nav, base, { taille: TAILLES[t], graine: t + 1 });
    dit('── ' + page.nom);
    await attendre(150); await regarder(page, 'accueil'); await capture(page, page.nom + '-accueil');
    for (a = 0; a < ages.length; a++) for (k = 0; k < liste[ages[a]].length; k++) {
      if (SEUL && liste[ages[a]][k].id !== SEUL) continue;
      var debut = Date.now(), bien = await jouerActivite(page, ages[a], k, liste[ages[a]][k]);
      dit('   ' + ages[a] + ' ans · ' + liste[ages[a]][k].id + (bien ? ' ✓' : ' ✗') + ' (' + (Date.now() - debut) + ' ms)');
    }
    if (!SEUL) {
      // tout est fait : la maison, les défis à cocher, la mémoire
      await touche(page, '#versFoyer'); await attendre(80); await regarder(page, 'maison finie'); await capture(page, page.nom + '-maison-finie');
      var memo = await page.evaluate(function () { return JSON.parse(localStorage.getItem('maison-v1')); }), dernier = ages[ages.length - 1];
      ok(memo.fait[dernier].length === liste[dernier].length, page.nom + ' : toutes les activités sont retenues (' + memo.fait[dernier].length + ')');
      ok(Object.keys(memo.paquets).length >= 2, page.nom + ' : les paquets de cartes sont notés');
      var album = await page.evaluate(function (x) { return JSON.parse(localStorage.getItem('cartes-album-' + x) || '{}'); }, dernier);
      ok(album.paquets === Math.floor(liste[dernier].length / 3), page.nom + ' : un paquet toutes les trois activités (' + album.paquets + ')');
      await touche(page, '#versDefis'); await attendre(80); await regarder(page, 'défis'); await capture(page, page.nom + '-defis');
      await touche(page, '.defi[data-id="' + liste[dernier][0].id + '"]'); await attendre(60);
      ok(await page.evaluate(function (x) { return !!JSON.parse(localStorage.getItem('maison-v1')).defis[x.a][x.id]; }, { a: dernier, id: liste[dernier][0].id }), page.nom + ' : un défi coché est retenu');
      await touche(page, '#finDefis'); await attendre(60);
      ok(await page.evaluate(function () { return !!document.querySelector('.mission .envrai'); }), page.nom + ' : la petite maison du défi fait apparaît');
      await regarder(page, 'maison avec défi');
    }
    await page.context().close();
  }

  if (!SEUL && !VITE) {
    /* ── au clavier seulement ── */
    dit('── clavier');
    page = await ouvrir(nav, base, { taille: [1366, 768, false] });
    async function entree(sel) { await page.focus(sel); await page.keyboard.press('Enter'); await attendre(50); }
    await entree('#age4'); await entree('.mission[data-i="2"]');
    var s = await solution(page), e;
    await entree('.piece[data-p="' + s.poses[0][0] + '"]'); await page.focus('.zone[data-z="' + s.poses[0][1] + '"]'); await page.keyboard.press(' '); await attendre(60);
    ok((await solution(page)).poses.length === s.poses.length - 1, 'clavier : poser une pièce avec Entrée puis Espace');
    while ((s = await solution(page)).poses.length) { await entree('.piece[data-p="' + s.poses[0][0] + '"]'); await entree('.zone[data-z="' + s.poses[0][1] + '"]'); }
    ok((await etat(page)).gagnee, 'clavier : la manche de rangement se gagne au clavier');
    ok(await page.evaluate(function () { return document.activeElement.id === 'suite'; }), 'clavier : le bouton Continuer reçoit le focus');
    await page.keyboard.press('Escape'); await attendre(50); ok((await etat(page)).ecran === 'foyer', 'clavier : Échap revient à la maison');
    await page.keyboard.press('Escape'); await entree('#age7'); await entree('.mission[data-i="0"]');
    for (var q = 0; q < 3; q++) { await page.focus('.rond[data-k="vers"]'); await page.keyboard.press('Enter'); await attendre(60); }
    ok((await etat(page)).gagnee, 'clavier : les lacets se font au clavier');
    await page.keyboard.press('Escape'); await entree('.mission[data-i="3"]');
    s = await solution(page); for (q = 0; q < s.paires.length; q++) { await entree('.brin[data-id="' + s.paires[q][0] + '"]'); await entree('.brin[data-id="' + s.paires[q][1] + '"]'); }
    ok((await etat(page)).gagnee, 'clavier : relier se fait au clavier');
    ok(page.erreurs.length === 0, 'clavier : ' + page.erreurs.join(' | '));
    await page.context().close();

    /* ── les pannes ── */
    dit('── pannes');
    var cas = [
      ['mémoire abîmée', { memo: '{"fait":{"4":["habille","habille","inconnu",7],"7":"oups"},"etoiles":{"4":{"habille":99}},"defis":[1],"paquets":[1,2],"muet":"oui"}' }],
      ['mémoire illisible', { memo: '{{{' }],
      ['mémoire interdite', { init: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } }],
      ['sans paquet.js', { sansPaquet: true }],
      ['sans voix ni son', { init: function () { delete window.speechSynthesis; window.speechSynthesis = undefined; window.AudioContext = undefined; window.webkitAudioContext = undefined; } }],
      ['moins de mouvement', { calme: true, taille: [844, 390, true] }],
      ['sans raccourcis', { requete: '', taille: [390, 844, true] }]
    ];
    for (var c = 0; c < cas.length; c++) {
      var opt = cas[c][1]; opt.taille = opt.taille || [1024, 768, true];
      page = await ouvrir(nav, base, opt); page.nom = cas[c][0];
      await attendre(120);
      if (cas[c][0] === 'mémoire abîmée') ok(await page.evaluate(function () { return document.querySelector('#age4 .ou').textContent.trim() === '1 / 8'; }), 'mémoire abîmée : on garde ce qui est valable, sans doublon');
      var lent = opt.requete === '';
      if (lent) LENT = true;
      for (k = 0; k < (lent ? 1 : 3); k++) await jouerActivite(page, 4, k, liste[4][k], { sansErreur: k > 0, sansRegard: true });
      if (lent) LENT = !!option('lent');
      if (cas[c][0] === 'sans paquet.js') ok(await page.evaluate(function () { return !!document.querySelector('.cadeau') && !document.querySelector('.cadeau a'); }), 'sans paquet.js : la fête félicite sans lien mort');
      if (cas[c][0] !== 'mémoire interdite' && !lent && cas[c][0] !== 'sans paquet.js' && cas[c][0] !== 'mémoire abîmée') ok(await page.evaluate(function () { return !!document.querySelector('.cadeau a[href*="cartes/index.html?age=4"]'); }), cas[c][0] + ' : le paquet de cartes est offert après trois activités');
      ok(page.erreurs.length === 0, cas[c][0] + ' : ' + page.erreurs.join(' | '));
      await page.context().close();
    }
    // on tourne l'écran en pleine manche : tout se replace
    page = await ouvrir(nav, base, { taille: [390, 844, true] }); page.nom = 'écran tourné';
    await touche(page, '#age7');
    for (k = 0; k < liste[7].length; k++) {
      await page.setViewportSize({ width: 390, height: 844 }); await attendre(60);
      await touche(page, '.mission[data-i="' + k + '"]'); await attendre(120);
      await page.setViewportSize({ width: 844, height: 390 }); await attendre(220); await regarder(page, liste[7][k].id + ' couché');
      await page.setViewportSize({ width: 768, height: 1024 }); await attendre(220); await regarder(page, liste[7][k].id + ' 768x1024'); await capture(page, 'tourne-768-' + liste[7][k].id);
      await page.setViewportSize({ width: 320, height: 568 }); await attendre(220); await regarder(page, liste[7][k].id + ' 320x568'); await capture(page, 'tourne-320-' + liste[7][k].id);
      await page.setViewportSize({ width: 390, height: 844 }); await attendre(120);
      await touche(page, '#maison'); await attendre(60);
    }
    await page.context().close();
  }

  await nav.close(); serveur.close();
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec' + (echecs.length > 1 ? 's' : '') + (CAPTURES ? ', ' + numero + ' captures dans ' + CAPTURES : ''));
  if (echecs.length) { var vus = {}; echecs.forEach(function (x) { var c = x.replace(/\d+/g, '#'); vus[c] = (vus[c] || 0) + 1; }); dit(Object.keys(vus).slice(0, 60).map(function (x) { return '  ' + vus[x] + ' × ' + x; }).join('\n')); }
  process.exit(echecs.length ? 1 : 0);
})().catch(function (e) { console.error(e); process.exit(1); });
