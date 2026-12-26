#!/usr/bin/env node
// node outils/jouer.js [--captures dossier] [--age 4] [--seul activite] [--taille 390x844d,1366x768] [--vite 3] [--scenes]
// Joue vraiment au moulin à mots dans Chromium (Playwright) : tous les sacs, aux deux âges, les trois niveaux de chacun,
// de la première à la dernière question, au doigt et à la souris, aux quatre tailles d'écran
// (390x844, 844x390, 1024x768 au doigt, 1366x768 à la souris). À chaque question, une erreur volontaire d'abord
// (le meunier doit aider), puis la bonne réponse. Puis les scènes : paquet de cartes, rechargement, clavier, sans mémoire.
// À chaque écran : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, aucun texte coupé.
// --vite n : les attentes du jeu sont n fois plus courtes (pour aller plus vite ; sans l'option, le vrai rythme).
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;
var M = require('../grands.js');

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
var tactile = false, ou = '';
async function centre(page, sel) {
  var b = await page.locator(sel).first().boundingBox();
  if (!b) { await capture(page, 'INTROUVABLE'); throw new Error('introuvable : ' + sel + ' (' + ou + ')'); }
  return { x: b.x + b.width / 2, y: b.y + b.height / 2, b: b };
}
async function toucher(page, sel) {
  var c = await centre(page, sel);
  // le doigt doit bien tomber sur la cible (rien ne la recouvre)
  var dessus = await page.evaluate(function (a) { var e = document.elementFromPoint(a[0], a[1]), c = document.querySelector(a[2]); return !!(e && c && (c === e || c.contains(e))); }, [c.x, c.y, sel]);
  ok(dessus, ou + ' : ' + sel + ' est recouvert par autre chose');
  if (tactile) await page.touchscreen.tap(c.x, c.y); else await page.mouse.click(c.x, c.y);
}
function etat(page) {
  return page.evaluate(function () {
    var e = window.Moulin.encours, f = document.querySelector('#fin');
    return { e: e, ecran: document.body.dataset.ecran, fin: !f.hidden, texte: document.querySelector('#consigne-txt').textContent.replace(/\u00a0/g, ' ') };
  });
}
async function aide(page, quoi, motif) { var e = await etat(page); ok(motif.test(e.texte), ou + ' : après ' + quoi + ', le meunier doit aider (« ' + e.texte + ' »)'); }
async function attendreSuite(page, i) {
  try {
    await page.waitForFunction(function (q) { var e = window.Moulin.encours; return !document.querySelector('#fin').hidden || (e && e.i !== q) || !!document.querySelector('#continuer'); }, i, { timeout: 20000 });
    if (await page.locator('#continuer').count()) {
      await controle(page, 'règle affichée');
      await toucher(page, '#continuer');
      await page.waitForFunction(function (q) { var e = window.Moulin.encours; return !document.querySelector('#fin').hidden || (e && e.i !== q); }, i, { timeout: 5000 });
    }
    return true;
  } catch (x) { var s = await etat(page); ok(false, ou + ' : la question ne se termine pas (« ' + s.texte + ' »)'); return false; }
}

/* ───────── les contrôles d'un écran ───────── */
// On attend la fin des animations d'entrée (les animations sans fin, elles, tournent toujours).
function pose(page) { return page.waitForFunction(function () { return document.getAnimations().every(function (a) { var t = a.effect && a.effect.getComputedTiming(); return !t || t.iterations === Infinity || a.playState !== 'running' || /^(nuage|ble|ailes|aide|hop|lueur|coucou)$/.test(a.animationName || ''); }); }, null, { timeout: 5000 }).catch(function () {}); }
async function controle(page, quoi) {
  await pose(page);
  var pb = await page.evaluate(function (MIN) {
    var pb = [], W = innerWidth, H = innerHeight, scene = document.querySelector('#scene');
    var voile = Array.prototype.filter.call(document.querySelectorAll('.voile'), function (v) { return !v.hidden; })[0];
    var sec = voile || document.querySelector('main > section:not([hidden])');
    function vis(e) { var r = e.getBoundingClientRect(), s = getComputedStyle(e); return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none' && !e.closest('[hidden]'); }
    function nom(e) { return e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') + (e.className && e.className.baseVal === undefined ? '.' + String(e.className).trim().replace(/\s+/g, '.') : ''); }
    function r2(r) { return Math.round(r.left) + ',' + Math.round(r.top) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height); }
    var tous = Array.prototype.slice.call(sec.querySelectorAll('*')).concat(voile ? [] : Array.prototype.slice.call(document.querySelectorAll('.barre *')));
    var sr = scene.getBoundingClientRect(), dansJeu = !voile && sec.id === 'jeu';
    tous.forEach(function (e) {
      if (e.ownerSVGElement || e.tagName === 'svg' || !vis(e) || e.closest('.rayons-fete, .lueur, .lu, [aria-hidden=true].vedette')) return;
      var r = e.getBoundingClientRect(), s = getComputedStyle(e);
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors de l’écran : ' + nom(e) + ' ' + r2(r));
      if (dansJeu && scene.contains(e) && e !== scene && (r.left < sr.left - 2 || r.top < sr.top - 2 || r.right > sr.right + 2 || r.bottom > sr.bottom + 2)) pb.push('déborde de la scène : ' + nom(e) + ' ' + r2(r) + ' / ' + r2(sr));
      var texteA = Array.prototype.some.call(e.childNodes, function (c) { return c.nodeType === 3 && c.textContent.trim(); });
      var lh = parseFloat(s.lineHeight) || parseFloat(s.fontSize) * 1.2, trop = e.scrollHeight - e.clientHeight;
      if (texteA && e.clientWidth > 0 && (e.scrollWidth > e.clientWidth + 1 || trop > lh * 0.75 || (trop > 1 && s.overflowY !== 'visible'))) pb.push('texte coupé : ' + nom(e) + ' « ' + e.textContent.slice(0, 40) + ' » ' + e.scrollWidth + '>' + e.clientWidth + ' ' + e.scrollHeight + '>' + e.clientHeight);
      if (texteA && parseFloat(s.fontSize) < 12) pb.push('texte trop petit : ' + nom(e) + ' ' + s.fontSize);
      if (e.matches('button, a, [role=button]') && !e.disabled && s.pointerEvents !== 'none' && ((e.offsetWidth || r.width) < MIN - 0.5 || (e.offsetHeight || r.height) < MIN - 0.5)) pb.push('cible trop petite : ' + nom(e) + ' ' + r2(r));
    });
    // un dessin remplit sa carte ou son bouton (pas une miette au milieu)
    Array.prototype.forEach.call(sec.querySelectorAll('button > svg, a > svg, button > span > svg'), function (g) {
      var b = g.closest('button, a'); if (!vis(b) || !vis(g)) return; var rb = b.getBoundingClientRect(), rg = g.getBoundingClientRect(), carte = b.classList.contains('carte-mot');
      if (rg.width < (carte ? 0.7 * rb.width : 18) || rg.height < (carte ? 0.7 * rb.height : 18)) pb.push('dessin trop petit : ' + nom(b) + ' ' + r2(rb) + ' → ' + Math.round(rg.width) + 'x' + Math.round(rg.height));
    });
    var boite = voile && voile.querySelector('.fournee, .etal');
    if (boite && boite.scrollHeight > boite.clientHeight + 2) pb.push('il faut faire défiler ' + nom(boite) + ' : ' + boite.scrollHeight + '>' + boite.clientHeight);
    if (dansJeu) {
      var z = ['#consigne', '#scene', '.barre'].map(function (q) { return document.querySelector(q); }).map(function (e) { return { e: e, r: e.getBoundingClientRect() }; });
      for (var i = 0; i < z.length; i++) for (var j = i + 1; j < z.length; j++) {
        var a = z[i].r, b = z[j].r;
        if (Math.min(a.right, b.right) - Math.max(a.left, b.left) > 1 && Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top) > 1) pb.push('se chevauchent : ' + nom(z[i].e) + ' ' + r2(a) + ' et ' + nom(z[j].e) + ' ' + r2(b));
      }
      if (sr.height < 150 || sr.width < 200) pb.push('scène trop petite : ' + r2(sr));
      var bt = Array.prototype.slice.call(scene.querySelectorAll('button')).filter(vis).map(function (e) { return { e: e, r: e.getBoundingClientRect() }; });
      for (i = 0; i < bt.length; i++) for (j = i + 1; j < bt.length; j++) {
        a = bt[i].r; b = bt[j].r; var lx = Math.min(a.right, b.right) - Math.max(a.left, b.left), ly = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top);
        if (lx > 3 && ly > 3 && !bt[i].e.classList.contains('intrus') && !bt[j].e.classList.contains('intrus')) { pb.push('boutons superposés : ' + nom(bt[i].e) + ' ' + r2(a) + ' et ' + nom(bt[j].e) + ' ' + r2(b)); i = bt.length; break; }
      }
    }
    return pb.slice(0, 6);
  }, MIN);
  ok(!pb.length, ou + ' ' + quoi + ' : ' + pb.join(' | '));
}
var nCap = 0;
async function capture(page, nom) { if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); await page.screenshot({ path: path.join(CAPTURES, nom + '.png') }); nCap++; } }

/* ───────── jouer une question : une erreur d'abord, puis la solution ───────── */
var J = {};
J.tape = async function (page, q) {
  var i, faux = q.n === 1 ? 2 : q.n - 1;
  await toucher(page, '#cible');
  for (i = 0; i < faux; i++) await toucher(page, '#tambour');
  await toucher(page, '#valider'); await aide(page, 'un mauvais compte', /Écoute bien/);
  await page.waitForFunction(function () { return /^À toi/.test(document.querySelector('#consigne-txt').textContent); }, null, { timeout: 15000 });
  await controle(page, 'après erreur');
  for (i = 0; i < q.n; i++) await toucher(page, '#tambour');
  await toucher(page, '#valider');
};
J.images = async function (page, q, deux) {
  var faux = q.choix.filter(function (k) { return k !== q.bon; });
  await toucher(page, '#cible');
  for (var i = 0; i < (deux ? Math.min(2, faux.length) : 1); i++) { await toucher(page, '.choix[data-k="' + faux[i] + '"]'); await aide(page, 'une mauvaise image', /Essaie encore/); }
  if (deux || q.choix.length === 2) ok(await page.locator('.choix.aide[data-k="' + q.bon + '"]').count() === 1, ou + ' : la bonne image doit briller après les erreurs');
  await controle(page, 'après erreur');
  await page.waitForTimeout(700 / VITE);
  await toucher(page, '.choix[data-k="' + q.bon + '"]');
};
J.chasse = async function (page, q) {
  var faux = q.choix.filter(function (k) { return q.bons.indexOf(k) < 0; });
  await toucher(page, '#cible');
  await toucher(page, '.choix[data-k="' + faux[0] + '"]'); await aide(page, 'une mauvaise image', /on n’entend pas/);
  await page.waitForTimeout(700 / VITE);
  for (var i = 0; i < q.bons.length; i++) { await toucher(page, '.choix[data-k="' + q.bons[i] + '"]'); if (i === 0) await controle(page, 'un mot trouvé'); }
};
J.qcm = async function (page, q, deux) {
  var faux = q.choix.map(function (c, i) { return i; }).filter(function (i) { return q.choix[i] !== q.bon; });
  for (var i = 0; i < (deux ? Math.min(2, faux.length) : 1); i++) { await toucher(page, '.tuile[data-i="' + faux[i] + '"]'); await aide(page, 'une mauvaise réponse', /^Indice : .|Écoute bien|intrus|comment ça sonne|un seul|Pas ici\. «|Cherche qui|Quel mot irait|autre mot|Pas cette fois\. ./i); }
  await controle(page, 'après erreur');
  await page.waitForTimeout(700 / VITE);
  await toucher(page, '.tuile[data-i="' + q.choix.indexOf(q.bon) + '"]');
};
J.ordre = async function (page, q) {
  // d'abord un mauvais ordre (les deux premières pièces échangées), une pièce reprise au passage, puis le bon
  var pose = async function (texte) {
    var j = await page.evaluate(function (t) { var p = Array.prototype.filter.call(document.querySelectorAll('#pieces .piece:not(.posee)'), function (x) { return x.textContent === t; })[0]; return p ? p.dataset.j : null; }, texte);
    if (j === null) throw new Error('pièce introuvable : ' + texte + ' (' + ou + ')');
    await toucher(page, '.piece[data-j="' + j + '"]');
  };
  var s = q.solution, faux = s.slice(), k = 1; while (k < s.length && s[k] === s[0]) k++;
  if (k < s.length) { faux[0] = s[k]; faux[k] = s[0]; }
  await pose(faux[0]);
  await toucher(page, '.case[data-i="0"]');
  ok(await page.locator('.case.pleine').count() === 0, ou + ' : toucher une case reprend la pièce');
  for (var i = 0; i < faux.length; i++) await pose(faux[i]);
  if (k < s.length) {
    // le meunier relit le mot (une demi-seconde), secoue les cases fausses, puis les vide
    await page.waitForFunction(function () { return !!document.querySelector('.case.faux'); }, null, { timeout: 5000 }).catch(function () {});
    await aide(page, 'un mauvais ordre', /Presque|Pas dans cet ordre|Pas encore|Ce n’est pas ça/);
    await page.waitForFunction(function () { return !document.querySelector('.case.faux') && document.querySelectorAll('.case.pleine').length < document.querySelectorAll('.case').length; }, null, { timeout: 5000 });
    await controle(page, 'après erreur');
    var vides = await page.evaluate(function () { return Array.prototype.map.call(document.querySelectorAll('.case'), function (c) { return !c.classList.contains('pleine'); }); });
    for (i = 0; i < s.length; i++) if (vides[i]) await pose(s[i]);
  }
};

async function jouerSerie(page, age, id, niv, taille) {
  for (;;) {
    var e = await etat(page);
    if (e.fin) break;
    if (!e.e) { ok(false, ou + ' : plus de question ni de fin (' + e.ecran + ')'); return false; }
    var i = e.e.i, q = e.e.q;
    ou = taille + ' ' + age + ' ans ' + id + ' niv ' + niv + ' q' + (i + 1);
    ok(e.e.act === id && e.e.niv === niv, ou + ' : la série jouée est la bonne (' + e.e.act + ' ' + e.e.niv + ')');
    await controle(page, 'au départ');
    await capture(page, taille + '-' + age + '-' + id + '-' + niv + '-' + (i + 1));
    await J[q.t](page, q, i === 1);
    if (!await attendreSuite(page, i)) { await capture(page, 'ECHEC-' + taille + '-' + age + '-' + id + '-' + niv + '-' + (i + 1)); return false; }
  }
  ou = taille + ' ' + age + ' ans ' + id + ' niv ' + niv + ' fin';
  await page.waitForTimeout(1000 / VITE + 500);
  await controle(page, ''); await capture(page, taille + '-' + age + '-' + id + '-' + niv + '-fin');
  return true;
}
async function jouerSac(page, age, id, taille, depuis) {
  await toucher(page, '.sac[data-id="' + id + '"]');
  for (var niv = depuis || 1; niv <= 3; niv++) {
    if (!await jouerSerie(page, age, id, niv, taille)) return false;
    if (niv < 3) await toucher(page, '#fin-suite');
  }
  await toucher(page, '#fin-carte');
  ok(await page.locator('.sac.fini[data-id="' + id + '"]').count() === 1, ou + ' : le sac est marqué fini');
  return true;
}

// À 4 ans on ne lit pas : ce qui s'affiche est dit, on peut le réécouter, et la voix se tait quand il faut.
async function voix4(nav, base) {
  dit('Voix : une sauvegarde abîmée, la carte, une question, l’étal, la fin');
  var ctx = await nav.newContext({ viewport: { width: 1024, height: 768 }, reducedMotion: 'reduce' }); await preparer(ctx);
  await ctx.addInitScript(function () {
    window.__dit = [];
    Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { getVoices: function () { return []; }, addEventListener: function () {}, cancel: function () { window.__dit.push('[stop]'); },
      speak: function (u) { window.__dit.push(u.text); setTimeout(function () { if (u.onend) u.onend(); }, 30); } } });
    if (!localStorage.getItem('jeu-moulin-v1')) localStorage.setItem('jeu-moulin-v1', '{"niv":{"4":null,"7":3},"vu":{"4":null}}');
  });
  var page = await ctx.newPage(), err = []; page.on('pageerror', function (e) { err.push(String(e)); });
  tactile = false; ou = 'voix à 4 ans';
  var entendre = async function (re, quoi) {
    var bon = await page.waitForFunction(function (s) { return window.__dit.some(function (t) { return new RegExp(s).test(t); }); }, re.source, { timeout: 8000 }).then(function () { return true; }, function () { return false; });
    ok(bon, ou + ' : ' + quoi + ' (' + (await page.evaluate(function () { return window.__dit.slice(-4).join(' / '); })) + ')'); await page.evaluate(function () { window.__dit = []; });
  };
  await page.goto(base); await page.click('.age[data-age="4"]');
  await entendre(/Choisis un sac.*Celui qui brille/, 'la carte dit quoi faire et quel sac brille');
  await page.click('#redire-carte'); await entendre(/Choisis un sac/, 'la carte se réécoute');
  await page.click('.sac[data-id="lettre"]');
  var q = (await etat(page)).e.q;
  await entendre(/Par quelle lettre commence/, 'la question est dite');
  await entendre(new RegExp('^' + q.choix[q.choix.length - 1] + '$'), 'les lettres proposées sont dites');
  await page.click('#redire'); await page.click('#btn-etal'); await entendre(/étal du boulanger/, 'l’étal est dit');
  await page.waitForTimeout(2500);
  ok(!(await page.evaluate(function () { return window.__dit.some(function (t) { return t !== '[stop]'; }); })), ou + ' : la question ne parle pas par-dessus l’étal');
  await page.click('#fermer-etal'); await page.click('#redire'); await entendre(/Par quelle lettre commence/, 'la question se réécoute après l’étal');
  await page.click('#btn-retour');
  await toucher(page, '.sac[data-id="rime"]'); await jouerSerie(page, 4, 'rime', 1, 'voix');
  await entendre(/touche le bouton vert/, 'la fin nomme le bouton vert');
  await page.click('#redire-fin'); await entendre(/touche le bouton vert/, 'la fin se réécoute');
  ok(!err.length, ou + ' : aucune erreur JavaScript (' + err.join(' | ') + ')');
  await ctx.close();
}

async function scenes(nav, base) {
  await voix4(nav, base);
  dit('Scènes : paquet de cartes, rechargement, étal, clavier, sans mémoire');
  var ctx = await nav.newContext({ viewport: { width: 1024, height: 768 }, hasTouch: false, reducedMotion: 'reduce' }); await preparer(ctx);
  var page = await ctx.newPage(), err = [];
  page.on('pageerror', function (e) { err.push(String(e)); }); page.on('console', function (m) { if (m.type() === 'error' && !/ERR_FAILED/.test(m.text())) err.push(m.text()); });
  tactile = false; ou = 'scènes';
  await page.goto(base); await page.click('.age[data-age="4"]');
  await jouerSac(page, 4, 'rime', 'scène');
  var album = await page.evaluate(function () { return localStorage.getItem('cartes-album-4'); });
  ok(album && JSON.parse(album).paquets === 1 && JSON.parse(album).recus['moulin-4-rime'] === 1, 'un sac fini (trois niveaux) : un paquet de cartes dans l’album (' + album + ')');
  var memo = await page.evaluate(function () { return localStorage.getItem('jeu-moulin-v1'); });
  ok(memo && JSON.parse(memo).niv[4].rime === 3, 'la progression est notée sous jeu-moulin-v1 (' + memo + ')');
  await page.reload();
  ok(await page.locator('.age.dernier[data-age="4"]').count() === 1, 'après rechargement, le dernier âge est rappelé');
  await page.click('.age[data-age="4"]');
  ok(await page.locator('.sac.fini').count() === 1, 'après rechargement, le sac fini le reste');
  // rejouer le sac fini ne redonne pas de paquet
  await jouerSac(page, 4, 'rime', 'scène', 3);
  album = await page.evaluate(function () { return localStorage.getItem('cartes-album-4'); });
  ok(JSON.parse(album).paquets === 1, 'rejouer un sac fini ne redonne pas de paquet');
  // l'étal
  ou = 'étal'; await page.click('#btn-etal'); await controle(page, ''); await capture(page, 'scene-etal');
  await page.keyboard.press('Escape'); ok(await page.locator('#etal').isHidden(), 'Échap ferme l’étal');
  // au clavier seulement
  ou = 'clavier';
  await page.locator('.sac[data-id="lettre"]').focus(); await page.keyboard.press('Enter');
  var e = await etat(page);
  await page.locator('.tuile[data-i="' + e.e.q.choix.indexOf(e.e.q.bon) + '"]').focus(); await page.keyboard.press('Enter');
  ok(await attendreSuite(page, 0), 'au clavier, une question à choix se termine');
  await page.click('#btn-retour');
  await page.locator('.sac[data-id="assemble"]').focus(); await page.keyboard.press('Enter');
  e = await etat(page);
  for (var i = 0; i < e.e.q.solution.length; i++) { await page.locator('#pieces .piece:not(.posee)', { hasText: new RegExp('^' + e.e.q.solution[i] + '$') }).first().focus(); await page.keyboard.press(i % 2 ? ' ' : 'Enter'); }
  ok(await attendreSuite(page, 0), 'au clavier, un mot se fabrique');
  await page.click('#btn-retour'); await page.click('#btn-retour');
  ok((await etat(page)).ecran === 'accueil', 'le bouton retour ramène à l’accueil');
  // le son coupé reste coupé
  await page.click('#btn-son'); await page.reload();
  ok(await page.locator('#btn-son[aria-pressed="true"]').count() === 1, 'le son coupé est gardé après rechargement');
  // sans mémoire (localStorage interdit) : le jeu marche quand même
  await page.addInitScript(function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); });
  await page.goto(base); await page.click('.age[data-age="7"]');
  await toucher(page, '.sac[data-id="famille"]'); await jouerSerie(page, 7, 'famille', 1, 'sans mémoire');
  ok(!err.length, 'scènes : aucune erreur JavaScript (' + err.join(' | ') + ')');
  await ctx.close();
}

async function uneTaille(nav, base, T) {
  var taille = T[0] + 'x' + T[1], t0 = Date.now();
  var ctx = await nav.newContext({ viewport: { width: T[0], height: T[1] }, hasTouch: T[2], isMobile: false, deviceScaleFactor: 1 }); await preparer(ctx);
  var page = await ctx.newPage(), err = [];
  page.on('pageerror', function (e) { err.push(String(e)); }); page.on('console', function (m) { if ((m.type() === 'error' || m.type() === 'warning') && !/ERR_FAILED/.test(m.text())) err.push(m.text()); });
  tactile = T[2];
  var ages = AGE ? [+AGE] : [4, 7, 9];
  for (var ai = 0; ai < ages.length; ai++) {
    var age = ages[ai], acts = M.activites[age];
    await page.goto(base); await page.evaluate(function () { localStorage.clear(); }); await page.goto(base);
    // la série difficile s'ouvre par « plus difficile », quand tous les sacs de la série d'avant sont moulus
    if (age === 9) { await page.evaluate(function (ids) { var n = {}; ids.forEach(function (i) { n[i] = 3; }); localStorage.setItem('jeu-moulin-v1', JSON.stringify({ age: '7', niv: { 4: {}, 7: n }, vu: {} })); }, M.activites[7].map(function (a) { return a.id; })); await page.goto(base); }
    ou = taille + ' accueil'; await page.waitForTimeout(300); await controle(page, ''); await capture(page, taille + '-accueil');
    await toucher(page, '.age[data-age="' + Math.min(age, 7) + '"]');
    if (age === 9) await toucher(page, '#plusDifficile');
    ok(await page.evaluate(function () { return document.body.dataset.serie; }) === String(age), taille + ' : la série ' + age + ' est ouverte');
    ou = taille + ' ' + age + ' ans carte'; await page.waitForTimeout(300); await controle(page, ''); await capture(page, taille + '-' + age + '-carte');
    for (var i = 0; i < acts.length; i++) {
      if (SEUL && acts[i].id !== SEUL) continue;
      var bien = false;
      try { bien = await jouerSac(page, age, acts[i].id, taille); } catch (x) { ok(false, ou + ' : ' + x.message); }
      if (!bien) { await page.goto(base); await toucher(page, '.age[data-age="' + Math.min(age, 7) + '"]'); if (age === 9) await toucher(page, '#plusDifficile'); }
    }
    ou = taille + ' ' + age + ' ans carte finie'; await controle(page, ''); await capture(page, taille + '-' + age + '-carte-finie');
    await toucher(page, '#btn-etal'); ou = taille + ' ' + age + ' ans étal'; await page.waitForTimeout(400); await controle(page, ''); await capture(page, taille + '-' + age + '-etal');
    await toucher(page, '#fermer-etal');
  }
  ok(!err.length, taille + ' : aucune erreur ni avertissement dans la console (' + err.slice(0, 4).join(' | ') + ')');
  dit(taille + (T[2] ? ' au doigt' : ' à la souris') + ' : ' + faits + ' contrôles, ' + echecs.length + ' échec(s), ' + Math.round((Date.now() - t0) / 1000) + ' s');
  await ctx.close();
}

(async function () {
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port + '/jeu-moulin/';
  var nav = await chromium.launch();
  if (SCENES !== true) for (var ti = 0; ti < TAILLES.length; ti++) await uneTaille(nav, base, TAILLES[ti]);
  if (SCENES || (!SEUL && !AGE && !option('taille'))) await scenes(nav, base);
  await nav.close(); srv.close();
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec(s)' + (CAPTURES ? ', ' + nCap + ' captures dans ' + CAPTURES : ''));
  if (echecs.length) {   // un résumé : chaque sorte de défaut une fois, avec le nombre de fois et un exemple
    var sortes = {};
    echecs.forEach(function (x) { x.split(' | ').forEach(function (m, i) { var c = (i ? m : m.replace(/^.*? : /, '')).replace(/\d+/g, 'n').slice(0, 70); (sortes[c] = sortes[c] || { n: 0, ex: x.split(' : ')[0] + ' → ' + m.slice(0, 200) }).n++; }); });
    Object.keys(sortes).sort(function (a, b) { return sortes[b].n - sortes[a].n; }).slice(0, 40).forEach(function (c) { dit(' - ' + sortes[c].n + ' × ' + sortes[c].ex); });
    process.exit(1);
  }
})().catch(function (e) { console.error(e); process.exit(1); });
