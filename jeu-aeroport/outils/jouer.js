#!/usr/bin/env node
// node outils/jouer.js [--taille 390x844d,1366x768] [--age 4] [--seul ballon] [--captures dossier] [--graine 3] [--lent] [--scenes]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les activités, aux deux âges, du premier au dernier défi,
// avec de vrais gestes (glisser les objets, garder le doigt sur la flamme, toucher les cases…) au doigt ou à la souris,
// et une erreur volontaire à chaque défi qui le permet. À chaque défi : aucune erreur JavaScript, cibles >= 44 px,
// rien hors de l'écran, aucun texte coupé. Puis les scènes « comme un enfant » (clavier, mémoire, pannes).
// Lance son propre serveur statique. Code de sortie 1 au moindre échec.
//   --taille    tailles à jouer (d : au doigt). Par défaut 390x844d,844x390d,1024x768d,1366x768
//   --lent      sans ?presse : on attend la fin des bravos (ou on touche la bulle pour passer)
//   --scenes    seulement les scènes
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), SEUL = option('seul'), AGE = option('age'), GRAINE = +(option('graine') || 1), LENT = !!option('lent'), SCENES = !!option('scenes');
var TAILLES = String(option('taille') || '390x844d,844x390d,1024x768d,1366x768').split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; quoi = String(quoi).slice(0, 400); if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function attendre(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

/* ───────── le serveur ───────── */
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

/* ───────── ouvrir une page ───────── */
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || [1024, 768, false];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, hasTouch: !!t[2], reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !/Failed to load resource|ERR_/.test(m.text())) erreurs.push('console.error : ' + m.text()); });
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });     // pas de réseau pendant les essais
  if (o.sansPaquet) await page.route(/paquet\.js/, function (r) { r.abort(); });
  if (o.init) await page.addInitScript(o.init);
  await page.goto(base + (o.requete != null ? o.requete : '?tout&graine=' + GRAINE + (LENT ? '' : '&presse')));
  var doigt = !!t[2], cdp = doigt ? await ctx.newCDPSession(page) : null, tenu = false;
  // de vrais gestes : la souris, ou le doigt (événements tactiles de Chromium)
  var G = {
    page: page, erreurs: erreurs, doigt: doigt, taille: t, ctx: ctx,
    bas: async function (x, y) { tenu = true; if (doigt) await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: x, y: y }] }); else { await page.mouse.move(x, y); await page.mouse.down(); } },
    vers: async function (x, y) { if (doigt) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: x, y: y }] }); else await page.mouse.move(x, y); },
    haut: async function () { if (!tenu) return; tenu = false; if (doigt) await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); else await page.mouse.up(); },
    tape: async function (x, y) { await G.bas(x, y); await attendre(40); await G.haut(); await attendre(60); },
    glisse: async function (x1, y1, x2, y2) { await G.bas(x1, y1); for (var i = 1; i <= 8; i++) { await G.vers(x1 + (x2 - x1) * i / 8, y1 + (y2 - y1) * i / 8); await attendre(16); } await G.haut(); await attendre(80); },
    fermer: async function () { await ctx.close(); }
  };
  return G;
}
// le centre d'une zone de la scène (data-id), ou d'un élément de la page
function centre(G, sel) {
  return G.page.evaluate(function (sel) {
    var e = document.querySelector(sel); if (!e) return null;
    var z = e.querySelector('.zone') || e, r = z.getBoundingClientRect();
    return { x: r.left + r.width / 2, y: r.top + r.height / 2, w: r.width, h: r.height };
  }, sel);
}
function Zs(id) { return '#sv [data-id="' + id + '"]'; }
async function tapeSel(G, sel) { var c = await centre(G, sel); if (!c) { ok(false, 'introuvable : ' + sel); return; } await G.tape(c.x, c.y); }
async function glisseSel(G, de, vers) { var a = await centre(G, de), b = await centre(G, vers); if (!a || !b) { ok(false, 'introuvable : ' + de + ' ou ' + vers); return; } await G.glisse(a.x, a.y, b.x, b.y); }
function etat(G) { return G.page.evaluate(function () { var j = window.Aero.jeu; return { ecran: document.body.dataset.ecran, k: j.k, essais: j.essais, bloque: j.bloque, d: j.d, S: JSON.parse(JSON.stringify(j.S, function (k, v) { return k === 'g' || k === 'vol' ? undefined : v; })), cls: document.querySelector('#texte').className, texte: document.querySelector('#texte').textContent }; }); }
async function jusqua(G, f, ms, quoi) {
  var t0 = Date.now();
  while (Date.now() - t0 < (ms || 5000)) { if (await G.page.evaluate(f)) return true; await attendre(40); }
  ok(false, 'attente dépassée : ' + quoi); return false;
}

/* ───────── les contrôles de mise en page, à chaque défi ───────── */
function controle(G, ou) {
  return G.page.evaluate(function () {
    var pb = [], W = innerWidth, H = innerHeight, ecran = document.body.dataset.ecran;
    function vis(e) { var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && !e.closest('[hidden]') && getComputedStyle(e).visibility !== 'hidden'; }
    function nom(e) { return (e.id ? '#' + e.id : e.className && e.className.baseVal != null ? e.className.baseVal : e.className || e.tagName) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').slice(0, 40) + ' »'; }
    if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1) pb.push('la page déborde');
    Array.prototype.forEach.call(document.querySelectorAll('button, a'), function (e) {
      if (!vis(e) || e.classList.contains('pop')) return; var r = e.getBoundingClientRect();
      if (r.width < 43.5 || r.height < 43.5) pb.push('cible trop petite (' + Math.round(r.width) + 'x' + Math.round(r.height) + ') : ' + nom(e));
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors de l\'écran : ' + nom(e));
    });
    Array.prototype.forEach.call(document.querySelectorAll('#texte, .reponse, .rang span, .embarq .nom, .porte .quoi, .porte b, .btn, .val, #titre, h1, h2, .carton p, .enseigne p, .entete, .forme'), function (e) {
      if (!vis(e)) return;
      if (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + Math.max(e.className === 'val' ? 8 : 3, parseFloat(getComputedStyle(e).fontSize) * 0.35)) pb.push('texte coupé : ' + nom(e) + ' ' + e.scrollWidth + '>' + e.clientWidth + ' ou ' + e.scrollHeight + '>' + e.clientHeight);
      var r = e.getBoundingClientRect(); if (r.left < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('texte hors de l\'écran : ' + nom(e));
    });
    if (ecran === 'jeu') {
      var t = document.querySelector('#toile').getBoundingClientRect();
      if (t.width < 200 || t.height < 150) pb.push('scène trop petite : ' + Math.round(t.width) + 'x' + Math.round(t.height));
      Array.prototype.forEach.call(document.querySelectorAll('#sv [data-id] > .zone'), function (z) {
        var r = z.getBoundingClientRect(), vx = Math.min(r.right, t.right) - Math.max(r.left, t.left), vy = Math.min(r.bottom, t.bottom) - Math.max(r.top, t.top);
        if (r.width < 43.5 || r.height < 43.5) pb.push('zone trop petite (' + Math.round(r.width) + 'x' + Math.round(r.height) + ') : ' + nom(z.parentNode));
        else if (vx < 40 || vy < 40) pb.push('zone hors de la scène : ' + nom(z.parentNode));
      });
      Array.prototype.forEach.call(document.querySelectorAll('#sv text'), function (x) {
        var r = x.getBoundingClientRect(); if (!r.width) return;
        if (r.left < t.left - 1 || r.right > t.right + 1 || r.top < t.top - 3 || r.bottom > t.bottom + 3) pb.push('texte de la scène coupé : « ' + x.textContent + ' »');
        if (parseFloat(x.getAttribute('font-size')) < 12) pb.push('texte trop petit : « ' + x.textContent + ' »');
      });
      // deux zones à toucher ne doivent pas se recouvrir presque entièrement
      var b = document.querySelector('#bas').getBoundingClientRect();
      if (b.height && (b.bottom > H + 1 || b.right > W + 1)) pb.push('les commandes sortent de l\'écran');
    }
    return pb;
  }).then(function (pb) {
    pb.forEach(function (p) { ok(false, ou + ' : ' + p); });
    ok(G.erreurs.length === 0, ou + ' : ' + G.erreurs.join(' | ')); G.erreurs.length = 0;
  });
}
var nCap = 0;
async function capture(G, nom) { if (!CAPTURES) return; fs.mkdirSync(CAPTURES, { recursive: true }); await G.page.screenshot({ path: path.join(CAPTURES, nom + '.png') }); nCap++; }

/* ───────── jouer un défi : une erreur volontaire, puis la solution ───────── */
async function attendOups(G, avant, quoi) {
  var bon = await jusqua(G, 'window.Aero.jeu.essais > ' + avant, 6000, 'l\'erreur volontaire n\'a pas été relevée (' + quoi + ')');
  if (bon) { var e = await etat(G); ok(e.cls === 'aide' && e.texte.length > 8, quoi + ' : après une erreur, Pilou doit expliquer (' + e.cls + ' « ' + e.texte + ' »)'); }
}
async function tenir(G, quoi) { var c = await centre(G, '#bas [data-tenir="' + quoi + '"]'); if (!c) { ok(false, 'bouton à tenir introuvable : ' + quoi); return; } await G.bas(c.x, c.y); }
async function regler(G, cle, combien) { for (var i = 0; i < Math.abs(combien); i++) await tapeSel(G, '#bas [data-a="' + (combien > 0 ? 'plus' : 'moins') + '"][data-v="' + cle + '"]'); }

var JOUE = {};
JOUE.tri = async function (G, e, ou, k) {
  var d = e.d, autre = function (b) { return d.bacs.filter(function (x) { return x.id !== b; })[0].id; };
  for (var i = 0; i < d.objets.length; i++) {
    var ob = d.objets[i];
    if (i === 0) { var av = (await etat(G)).essais; await glisseSel(G, Zs('o' + ob.id), Zs('b' + autre(ob.bac))); await attendOups(G, av, ou + ' mauvais bac'); }
    if ((i + k) % 2) await glisseSel(G, Zs('o' + ob.id), Zs('b' + ob.bac));
    else { await tapeSel(G, Zs('o' + ob.id)); await tapeSel(G, Zs('b' + ob.bac)); }
    var s = await etat(G); ok(s.S.place[ob.id] === ob.bac, ou + ' : ' + ob.id + ' devrait être posé dans ' + ob.bac);
  }
};
JOUE.ranger = async function (G, e, ou, k) {
  var d = e.d, sol = await G.page.evaluate(function () { return window.Aero.solution(window.Aero.jeu.d).cases; }), n = sol.length, i;
  // d'abord à l'envers, on valide : erreur
  for (i = n - 1; i >= 0; i--) await tapeSel(G, Zs('o' + sol[i]));
  await capture(G, ou + '-faux');
  var av = (await etat(G)).essais; await tapeSel(G, '#bas [data-a="valider"]'); await attendOups(G, av, ou + ' ordre inversé');
  await controle(G, ou + ' (après erreur)');
  if (k % 2) { for (i = 0; i < Math.floor(n / 2); i++) await glisseSel(G, Zs('o' + sol[i]), Zs('c' + i)); }          // on échange en glissant
  else { for (i = 0; i < n; i++) await tapeSel(G, Zs('o' + sol[i])); for (i = 0; i < n; i++) await glisseSel(G, Zs('o' + sol[i]), Zs('c' + i)); }
  var s = await etat(G); ok(JSON.stringify(s.S.cases) === JSON.stringify(sol), ou + ' : cases ' + JSON.stringify(s.S.cases) + ' au lieu de ' + JSON.stringify(sol));
  await tapeSel(G, '#bas [data-a="valider"]');
};
async function piloter(G, fonction, quoi, ms) {            // on garde ou on lâche les boutons comme le dit le pilote
  var t0 = Date.now(), tenu = null;
  while (Date.now() - t0 < ms) {
    var r = await G.page.evaluate(fonction);
    if (r.fini) break;
    if (r.cmd !== tenu) { await G.haut(); tenu = r.cmd; if (tenu) await tenir(G, tenu); }
    await attendre(25);
  }
  await G.haut();
  ok(Date.now() - t0 < ms, quoi + ' : le pilote n\'a pas fini en ' + ms / 1000 + ' s');
}
JOUE.souffle = async function (G, e, ou) {
  if (!e.d.mur) { var av = e.essais; await tenir(G, 'vent'); await jusqua(G, 'window.Aero.jeu.essais > ' + av, 9000, ou + ' souffler trop fort'); await G.haut(); await attendOups(G, av, ou + ' trop loin'); }
  await piloter(G, function () { var j = window.Aero.jeu; return { fini: j.bloque === 'fin' || j.d.type !== 'souffle', cmd: window.Aero.soufflePilote(j.d, j.S) ? 'vent' : null }; }, ou, 20000);
};
JOUE.chute = async function (G, e, ou) {
  var d = e.d, av;
  await tapeSel(G, Zs('o0')); var s = await etat(G); ok(s.cls === 'aide', ou + ' : toucher avant de lâcher doit donner un conseil');
  await tapeSel(G, '#bas [data-a="lacher"]'); await attendre(300); await capture(G, ou + '-chute');
  await jusqua(G, 'window.Aero.jeu.S.phase === "bas"', 8000, ou + ' chute');
  await controle(G, ou + ' (en bas)');
  av = (await etat(G)).essais; await tapeSel(G, Zs('o' + (d.rep === 0 ? 1 : 0))); await attendOups(G, av, ou + ' mauvais objet');
  await tapeSel(G, '#bas [data-a="lacher"]'); await jusqua(G, 'window.Aero.jeu.S.phase === "bas"', 8000, ou + ' deuxième chute');
  await tapeSel(G, Zs('o' + d.rep));
};
JOUE.ballon = async function (G, e, ou) {
  var d = e.d;
  if (d.soupape && d.etapes.length === 2 && !d.vents) {        // erreur volontaire : monter, puis tomber comme une pierre
    await tenir(G, 'feu'); await jusqua(G, 'window.Aero.jeu.S.y > 200', 15000, ou + ' montée'); await G.haut();
    var av = e.essais; await tenir(G, 'soupape'); await jusqua(G, 'window.Aero.jeu.essais > ' + av, 20000, ou + ' atterrissage brutal'); await G.haut(); await attendOups(G, av, ou + ' atterrissage brutal');
  }
  var c = 0;
  await piloter(G, function () { var j = window.Aero.jeu; return { fini: j.bloque === 'fin' || j.d.type !== 'ballon', cmd: window.Aero.ballonPilote(j.d, j.S) }; }, ou, 110000);
  void c;
};
JOUE.grille = async function (G, e, ou, k) {
  var d = e.d, av = e.essais, i, c, P;
  var faux = await G.page.evaluate(function () { var d = window.Aero.jeu.d, a = d.pistes.filter(function (p) { return p.coul !== d.coul; })[0]; if (!a) return null; var d2 = {}; for (var x in d) d2[x] = d[x]; d2.coul = a.coul; return window.Aero.chemin(d2); });
  async function suivre(chemin, mode) {
    var pos = await G.page.evaluate(function () { var S = window.Aero.jeu.S; return [S.c, S.r]; });
    if (mode === 2 && !G.doigt) { var tr = await G.page.evaluate(function () { return !!window.Aero.jeu.S.g.tr; }); for (i = 0; i < chemin.length; i++) { var p = tr ? [chemin[i][1], chemin[i][0]] : chemin[i]; await G.page.keyboard.press(p[0] > 0 ? 'ArrowRight' : p[0] < 0 ? 'ArrowLeft' : p[1] > 0 ? 'ArrowDown' : 'ArrowUp'); await attendre(30); } return; }
    if (mode === 1) {                                         // on fait glisser l'avion le long du chemin, d'un seul geste
      c = await centre(G, Zs('avion')); await G.bas(c.x, c.y);
      for (i = 0; i < chemin.length; i++) {
        pos = [pos[0] + chemin[i][0], pos[1] + chemin[i][1]];
        P = await G.page.evaluate(function (q) { var j = window.Aero.jeu, g = j.S.g, r = document.querySelector('#sv').getBoundingClientRect(), p = g.pos(q[0], q[1]); return { x: r.left + p.x, y: r.top + p.y }; }, pos);
        for (var s = 1; s <= 4; s++) { await G.vers(c.x + (P.x - c.x) * s / 4, c.y + (P.y - c.y) * s / 4); await attendre(12); }
        c = P;
      }
      await G.haut(); return;
    }
    for (i = 0; i < chemin.length; i++) { pos = [pos[0] + chemin[i][0], pos[1] + chemin[i][1]]; await tapeSel(G, Zs('c' + pos[0] + '_' + pos[1])); }
  }
  if (faux) { await suivre(faux, 0); await attendOups(G, av, ou + ' mauvaise piste'); var s2 = await etat(G); ok(s2.S.c === d.depart[0] && s2.S.r === d.depart[1], ou + ' : après une mauvaise piste, l\'avion revient au départ'); }
  var bon = await G.page.evaluate(function () { return window.Aero.chemin(window.Aero.jeu.d); });
  await suivre(bon, k % 3);
};
async function choisir(G, e, ou, sel) {
  var d = e.d, av = e.essais, fauxI = d.rep === 0 ? 1 : 0; await attendre(520);
  await tapeSel(G, sel(fauxI)); await attendOups(G, av, ou + ' mauvaise réponse');
  await controle(G, ou + ' (après erreur)');
  await tapeSel(G, sel(d.rep));
}
JOUE.exp = async function (G, e, ou) {
  var x = e.d.exp;
  if (x === 'feuille') await tapeSel(G, '#bas [data-a="lacher"]');
  else {
    await tenir(G, 'agir');
    if (x === 'seringue' || x === 'fusee') { await attendre(1700); await capture(G, ou + '-tenu'); }
    else await jusqua(G, 'window.Aero.jeu.S.pret', 9000, ou + ' expérience ' + x + ' (doigt appuyé)');
    var av = await etat(G); ok(!av.S.vu, ou + ' : la question ne doit pas arriver sous le doigt appuyé');
    await G.haut();
  }
  await jusqua(G, 'window.Aero.jeu.S.vu', 9000, ou + ' expérience ' + x); await G.haut();
  await attendre(550); await controle(G, ou + ' (question)'); await capture(G, ou + '-question');
  await choisir(G, await etat(G), ou, function (i) { return '#bas [data-a="choix"][data-v="' + i + '"]'; });
};
JOUE.tableau = async function (G, e, ou) { await choisir(G, e, ou, function (i) { return (e.d.mode === 'ligne' ? '#page' : '#bas') + ' [data-a="choix"][data-v="' + i + '"]'; }); };
JOUE.vent = async function (G, e, ou) { await choisir(G, e, ou, function (i) { return Zs('o' + i); }); };
JOUE.aile = async function (G, e, ou) {
  var d = e.d, av = e.essais, sol = await G.page.evaluate(function () { return window.Aero.solution(window.Aero.jeu.d); });
  await tapeSel(G, '#bas [data-a="valider"]'); await attendOups(G, av, ou + ' valider sans régler');
  if (d.libre.angle && d.but === 'porte') { await regler(G, 'angle', 5); av = (await etat(G)).essais; await capture(G, ou + '-decroche'); await tapeSel(G, '#bas [data-a="valider"]'); await attendOups(G, av, ou + ' décrochage'); }
  var s = (await etat(G)).S;
  if (d.libre.v) await regler(G, 'v', sol.v - s.v);
  if (d.libre.angle) await regler(G, 'angle', (sol.angle - s.angle) / 5);
  if (d.libre.forme) await tapeSel(G, '#bas [data-a="forme"][data-v="' + sol.forme + '"]');
  await attendre(250); await controle(G, ou + ' (réglé)'); await capture(G, ou + '-regle');
  await tapeSel(G, '#bas [data-a="valider"]');
};
JOUE.forces = async function (G, e, ou) {
  var av = e.essais, sol = await G.page.evaluate(function () { return window.Aero.solution(window.Aero.jeu.d); });
  await tapeSel(G, '#bas [data-a="valider"]'); await attendOups(G, av, ou + ' valider sans régler');
  await regler(G, 'L', sol.L - e.S.L); await regler(G, 'T', sol.T - e.S.T);
  await attendre(200); await controle(G, ou + ' (réglé)'); await capture(G, ou + '-regle');
  await tapeSel(G, '#bas [data-a="valider"]');
};
JOUE.lancer = async function (G, e, ou) {
  var d = e.d, av = e.essais, sol = await G.page.evaluate(function () { return window.Aero.solution(window.Aero.jeu.d); });
  if (!d.lire) { await tapeSel(G, '#bas [data-a="lancer"]'); await attendre(500); await capture(G, ou + '-vol'); await attendOups(G, av, ou + ' lancer raté'); await controle(G, ou + ' (raté)'); }
  var s = (await etat(G)).S;
  await regler(G, 'angle', (sol.angle - s.angle) / 10); await regler(G, 'force', sol.force - s.force);
  await tapeSel(G, '#bas [data-a="lancer"]');
  if (d.lire) {
    await jusqua(G, 'window.Aero.jeu.S.pose != null && !!document.querySelector("#bas .reponse")', 9000, ou + ' atterrissage');
    await attendre(550); await controle(G, ou + ' (mesure)'); await capture(G, ou + '-mesure');
    var faux = await G.page.evaluate(function (bon) { var b = Array.prototype.filter.call(document.querySelectorAll('#bas .reponse'), function (x) { return +x.getAttribute('data-v') !== bon; })[0]; return b.getAttribute('data-v'); }, sol.choix);
    av = (await etat(G)).essais; await tapeSel(G, '#bas [data-a="choix"][data-v="' + faux + '"]'); await attendOups(G, av, ou + ' mauvaise mesure');
    await tapeSel(G, '#bas [data-a="choix"][data-v="' + sol.choix + '"]');
  }
};
JOUE.para = async function (G, e, ou) {
  var d = e.d, av = e.essais, sol = await G.page.evaluate(function () { return window.Aero.solution(window.Aero.jeu.d); });
  if (d.mode === 'pari') {
    await tapeSel(G, Zs('p' + (1 - d.rep))); await attendre(500); await capture(G, ou + '-chute'); await attendOups(G, av, ou + ' mauvais pari');
    await jusqua(G, 'window.Aero.jeu.S.phase === "haut"', 3000, ou + ' retour en haut'); await tapeSel(G, Zs('p' + d.rep)); return;
  }
  await tapeSel(G, '#bas [data-a="lacher"]'); await attendOups(G, av, ou + ' mauvaise toile'); await capture(G, ou + '-rate'); await controle(G, ou + ' (raté)');
  await regler(G, 't', sol.t - (await etat(G)).S.t);
  await tapeSel(G, '#bas [data-a="lacher"]');
};

JOUE.calcul = async function (G, e, ou, k) {
  var d = e.d, av = e.essais, faux = Object.keys(d.pieges || {})[0]; if (faux == null) faux = String(Math.abs(d.rep) + 1);
  async function taper(t) {
    if (k === 2 && !G.doigt) { for (var i = 0; i < t.length; i++) await G.page.keyboard.press(t[i]); await G.page.keyboard.press('Enter'); return; }
    for (var j = 0; j < t.length; j++) await tapeSel(G, '#bas ' + (t[j] === '-' ? '[data-a="signe"]' : '[data-a="chiffre"][data-v="' + t[j] + '"]'));
    await tapeSel(G, '#bas [data-a="valider"]');
  }
  await tapeSel(G, '#bas [data-a="valider"]'); await attendOups(G, av, ou + ' valider sans rien taper'); av = (await etat(G)).essais;
  await tapeSel(G, '#bas [data-v="7"]'); await tapeSel(G, '#bas [data-a="efface"]');
  if (faux[0] !== '-' || d.signe) { await taper(faux); await attendOups(G, av, ou + ' mauvais calcul'); await controle(G, ou + ' (après erreur)'); }
  await taper(String(d.rep)); await attendre(60); await capture(G, ou + '-resolu');
};
async function jouerActivite(G, age, i, act, tag) {
  await G.page.evaluate(function (i) { document.querySelectorAll('.embarq')[i].click(); }, i);
  for (var k = 0; k < 5; k++) {
    var ou = tag + ' ' + age + ' ans ' + act.id + ' ' + (k + 1);
    await jusqua(G, 'document.body.dataset.ecran === "jeu" && window.Aero.jeu.k === ' + k + ' && !window.Aero.jeu.bloque', 12000, ou + ' : le défi ne commence pas');
    await attendre(120);
    var e = await etat(G);
    ok(e.d && JOUE[e.d.type], ou + ' : sorte inconnue');
    await controle(G, ou); await capture(G, [tag, age, i, act.id, k + 1].join('-'));
    await JOUE[e.d.type](G, e, ou, k);
    if (!await jusqua(G, 'window.Aero.jeu.bloque === "fin" || document.body.dataset.ecran === "fete" || window.Aero.jeu.k > ' + k, 9000, ou + ' : la solution n\'est pas acceptée')) return false;
    var f = await etat(G);
    if (f.ecran === 'jeu' && f.k === k) { ok(f.cls === 'oui', ou + ' : bulle de bravo attendue'); await controle(G, ou + ' (bravo)'); if (k === 4 || LENT) await capture(G, [tag, age, i, act.id, k + 1, 'bravo'].join('-')); }
    if (LENT && f.ecran === 'jeu' && f.k === k) { await attendre(400); if (k % 2) await tapeSel(G, '#texte'); }      // une fois sur deux, on touche la bulle pour passer
  }
  if (!await jusqua(G, 'document.body.dataset.ecran === "fete"', 12000, tag + ' ' + act.id + ' : pas de fête')) return false;
  await attendre(150); await controle(G, tag + ' ' + age + ' ans ' + act.id + ' fête'); await capture(G, [tag, age, i, act.id, 'fete'].join('-'));
  await tapeSel(G, '#versHall');
  await jusqua(G, 'document.body.dataset.ecran === "hall"', 3000, 'retour au hall');
  return true;
}

async function partie(nav, base, t) {
  var tag = t[0] + 'x' + t[1] + (t[2] ? 'd' : ''), A = require('../donnees.js'); globalThis.Aero = A; globalThis.Dessins = require('../dessins.js'); require('../scenes.js'); require('../grands.js');
  for (var a = 0; a < 3; a++) {
    var age = [4, 7, 9][a]; if (AGE && +AGE !== age) continue;
    var G = await ouvrir(nav, base, { taille: t, init: age === 9 ? 'try { if (!localStorage.getItem("aeroport-v1")) localStorage.setItem("aeroport-v1", ' + JSON.stringify(JSON.stringify({ fait: { 4: [], 7: A.ACT[7].map(function (x) { return x.id; }) }, paquets: {} })) + '); } catch (x) { /* rien */ }' : null }), t0 = Date.now();
    await controle(G, tag + ' accueil'); if (a === 0) await capture(G, tag + '-accueil');
    await tapeSel(G, '#age' + Math.min(age, 7)); await jusqua(G, 'document.body.dataset.ecran === "hall"', 3000, 'hall');
    if (age === 9) { await tapeSel(G, '#plusDifficile'); await jusqua(G, 'document.body.dataset.serie === "9"', 3000, 'série difficile'); }
    await controle(G, tag + ' hall ' + age); await capture(G, tag + '-' + age + '-hall');
    var acts = A.ACT[age], nb = 0;
    for (var i = 0; i < acts.length; i++) { if (SEUL && acts[i].id !== SEUL) continue; if (await jouerActivite(G, age, i, acts[i], tag)) nb++; else { await capture(G, tag + '-' + age + '-' + acts[i].id + '-ECHEC'); await G.page.evaluate(function () { document.querySelector('#maison').click(); }); await attendre(200); } }
    if (!SEUL) {
      await controle(G, tag + ' hall final ' + age); await capture(G, tag + '-' + age + '-hall-fin');
      var m = await G.page.evaluate(function (age) { return { fait: JSON.parse(localStorage.getItem('aeroport-v1')).fait[age].length, album: JSON.parse(localStorage.getItem('cartes-album-' + Math.min(age, 7)) || '{}').paquets || 0, etoiles: document.querySelectorAll('.embarq.fait').length }; }, age);
      ok(m.fait === acts.length && m.etoiles === acts.length, tag + ' ' + age + ' ans : ' + m.fait + ' activités retenues, ' + m.etoiles + ' étoiles, au lieu de ' + acts.length);
      ok(m.album === Math.floor(acts.length / 3) + (acts.length % 3 ? 1 : 0), tag + ' ' + age + ' ans : ' + m.album + ' paquets de cartes');
    }
    console.log(tag + ' ' + age + ' ans : ' + nb + ' activités jouées en ' + Math.round((Date.now() - t0) / 1000) + ' s');
    await G.fermer();
  }
}

/* ───────── les scènes « comme un enfant » ───────── */
async function scenes(nav, base) {
  var G, e, i;
  // 1. sans ?tout : les portes s'ouvrent une à une ; la mémoire survit au rechargement ; le son coupé aussi
  G = await ouvrir(nav, base, { requete: '?graine=2&presse' });
  await tapeSel(G, '#age4');
  e = await G.page.evaluate(function () { return Array.prototype.map.call(document.querySelectorAll('.embarq'), function (b) { return b.disabled; }); });
  ok(!e[0] && e[1] && e[2] && e[6], 'scène 1 : au début, seule la première porte est ouverte (' + e + ')');
  await G.page.evaluate(function () { document.querySelectorAll('.embarq')[2].click(); }); await attendre(100);
  ok((await etat(G)).ecran === 'hall', 'scène 1 : une porte fermée ne s\'ouvre pas');
  await tapeSel(G, '#son'); await G.page.reload(); await attendre(200);
  ok(await G.page.evaluate(function () { return document.querySelector('#son').getAttribute('aria-pressed') === 'true'; }), 'scène 1 : le son coupé est retenu');
  await controle(G, 'scène 1'); await G.fermer();
  // 2. tout au clavier : trier, tenir la barre d'espace pour souffler, les flèches pour rouler
  G = await ouvrir(nav, base, { taille: [1366, 768, false] });
  await G.page.focus('#age4'); await G.page.keyboard.press('Enter'); await attendre(150);
  await G.page.focus('.embarq'); await G.page.keyboard.press('Enter'); await attendre(250);
  e = await etat(G);
  for (i = 0; i < e.d.objets.length; i++) { await G.page.focus(Zs('o' + e.d.objets[i].id)); await G.page.keyboard.press('Enter'); await G.page.focus(Zs('b' + e.d.objets[i].bac)); await G.page.keyboard.press(' '); await attendre(60); }
  await jusqua(G, 'window.Aero.jeu.bloque === "fin" || window.Aero.jeu.k === 1', 3000, 'scène 2 : trier au clavier');
  await G.page.keyboard.press('Escape'); await attendre(100); ok((await etat(G)).ecran === 'hall', 'scène 2 : Échap ramène au hall');
  await G.page.evaluate(function () { document.querySelectorAll('.embarq')[2].click(); }); await attendre(250);
  await G.page.focus('#bas [data-tenir="vent"]'); await G.page.keyboard.down(' ');
  await jusqua(G, 'window.Aero.jeu.S.x > 60 || window.Aero.jeu.bloque === "fin"', 8000, 'scène 2 : souffler à la barre d\'espace'); await G.page.keyboard.up(' ');
  await jusqua(G, 'window.Aero.jeu.bloque === "fin" || window.Aero.jeu.k === 1', 6000, 'scène 2 : la plume arrive au nid');
  await G.page.keyboard.press('Escape'); await attendre(100);
  await G.page.evaluate(function () { document.querySelectorAll('.embarq')[6].click(); }); await attendre(250);
  var ch = await G.page.evaluate(function () { return window.Aero.chemin(window.Aero.jeu.d); });
  for (i = 0; i < ch.length; i++) await G.page.keyboard.press(ch[i][0] > 0 ? 'ArrowRight' : ch[i][0] < 0 ? 'ArrowLeft' : ch[i][1] > 0 ? 'ArrowDown' : 'ArrowUp');
  await jusqua(G, 'window.Aero.jeu.bloque === "fin" || window.Aero.jeu.k === 1', 3000, 'scène 2 : rouler aux flèches');
  await controle(G, 'scène 2'); await G.fermer();
  // 3. un enfant pressé : il tape partout très vite, quitte en plein défi, revient
  G = await ouvrir(nav, base, { taille: [844, 390, true] });
  await tapeSel(G, '#age7');
  for (var a = 0; a < 8; a++) {
    await G.page.evaluate(function (a) { document.querySelectorAll('.embarq')[a].click(); }, a); await attendre(200);
    for (i = 0; i < 14; i++) await G.tape(60 + (i * 97) % 740, 110 + (i * 53) % 260);
    await G.bas(700, 300); await G.vers(300, 200); await G.haut();
    await controle(G, 'scène 3 porte ' + (a + 1));
    await tapeSel(G, '#maison'); await attendre(120);
    ok((await etat(G)).ecran === 'hall', 'scène 3 : la maison ramène au hall');
  }
  await G.fermer();
  // 4. les pannes : mémoire interdite, pas de paquet.js, pas de voix, sauvegarde abîmée, moins de mouvement
  G = await ouvrir(nav, base, { sansPaquet: true, calme: true, init: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); } });
  await tapeSel(G, '#age4'); await jouerActivite(G, 4, 5, { id: 'valises' }, 'pannes'); await controle(G, 'scène 4 (pannes)'); await G.fermer();
  G = await ouvrir(nav, base, { init: function () { try { localStorage.setItem('aeroport-v1', '{"fait":{"4":["vole","vole","nimportequoi",7],"7":"oups"},"paquets":[1,2],"muet":"oui"}'); } catch (x) { /* rien */ } } });
  e = await G.page.evaluate(function () { return document.querySelector('#age4 .ou').textContent + ' ; ' + document.querySelector('#age7 .ou').textContent; });
  ok(e === '1 / 7 ; 0 / 8', 'scène 4 : une sauvegarde abîmée est nettoyée (' + e + ')'); await controle(G, 'scène 4 (sauvegarde abîmée)'); await G.fermer();
  // 5. on tourne l'écran en plein défi
  G = await ouvrir(nav, base, { taille: [390, 844, true] });
  await tapeSel(G, '#age7'); await G.page.evaluate(function () { document.querySelectorAll('.embarq')[2].click(); }); await attendre(300);
  await G.page.setViewportSize({ width: 844, height: 390 }); await attendre(300); await controle(G, 'scène 5 (couché)');
  await G.page.setViewportSize({ width: 390, height: 844 }); await attendre(300); await controle(G, 'scène 5 (debout)'); await G.fermer();
  console.log('scènes : jouées');
}

(async function () {
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port + '/jeu-aeroport/', nav = await chromium.launch();
  try {
    if (!SCENES) for (var i = 0; i < TAILLES.length; i++) await partie(nav, base, TAILLES[i]);
    if (SCENES || (!SEUL && !AGE && !option('taille'))) await scenes(nav, base);
  } catch (x) { ok(false, 'le joueur s\'est arrêté : ' + (x.stack || x)); }
  await nav.close(); srv.close();
  console.log('\n' + faits + ' contrôles, ' + echecs.length + ' échec(s)' + (CAPTURES ? ', ' + nCap + ' captures dans ' + CAPTURES : ''));
  if (echecs.length) { var vus = {}; echecs.forEach(function (x) { var c = x.replace(/^\S+ /, ''); vus[c] = (vus[c] || 0) + 1; }); console.log(Object.keys(vus).length + ' échecs distincts'); }
  process.exit(echecs.length ? 1 : 0);
})();
