#!/usr/bin/env node
// node jeu-engrenages/outils/jouer.js [--perf [fichier.json]] [--captures dossier] [--racine dossier] [--vite] [--scene mot] [--aides]
// Joue vraiment à L'atelier des engrenages dans Chromium (Playwright), au doigt : tous les défis aux deux âges et aux
// 5 tailles d'écran (glisser-déposer et toucher-toucher), puis les erreurs d'un enfant (chaque mauvaise pose doit être
// expliquée), les gestes brusques (double toucher, deux doigts, doigt qui sort de l'écran, geste annulé), les pannes
// (sauvegarde abîmée, mémoire interdite, pas de voix, pas de paquet.js), le bouton retour et le rechargement.
// Vérifie à chaque écran : aucune erreur JavaScript, rien hors de l'écran, aucun texte coupé, cibles tactiles >= 44 px.
// Lance son propre serveur statique sur un port libre et verifier.js. Code de sortie 1 au moindre échec.
//   --perf      mesure aussi la fluidité, processeur ralenti 4 fois (3 passes, médiane) ; écrit le détail dans le fichier donné
//   --perf-seule  rien que ces mesures
//   --captures  enregistre une image de chaque écran dans le dossier donné
//   --racine    sert un autre dossier que le site (pour comparer avec une ancienne version)
//   --vite      une seule taille d'écran (1180x820)
//   --scene mot seulement les scènes « comme un enfant » dont le nom contient ce mot (sans les parcours)
//   --aides     écrit toutes les aides rencontrées (pour les relire)
//   --polices dossier  sert la police du jeu depuis ce dossier (baloo.css et ses .woff2) au lieu de la police du système
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), cp = require('child_process');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(option('racine') || path.join(__dirname, '..', '..'));
var SCENE = option('scene'), CAPTURES = option('captures'), SEUL = !!option('perf-seule'), PERF = !!option('perf') || SEUL, VITE = !!option('vite'), AIDES = !!option('aides');
var TAILLES = VITE ? [[1180, 820]] : [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var POLICES = option('polices');                 // un dossier où sont rangées la feuille de style et les fichiers de la police (sinon : police du système)
var MIN = 44, JEU = 'jeu-engrenages/', CLE = 'engrenages-atelier';

var echecs = [], faits = 0, notes = [];
function ok(vrai, quoi) { faits++; if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return !!vrai; }
function dit(s) { console.log(s); }
function note(s) { if (notes.indexOf(s) < 0) notes.push(s); }

/* ───────── le serveur ───────── */
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png', svg: 'image/svg+xml', json: 'application/json' };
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
// o : { taille, calme, souris, sansPaquet, init (fonction lancée avant le jeu), memo (sauvegarde à poser, texte ou objet), sansAller }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || TAILLES[0];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: 1, hasTouch: !o.souris, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) {          // seulement les erreurs du jeu : pas celles des autres pages du site traversées par le bouton retour
    var u = (m.location() && m.location().url) || '';
    if (m.type() === 'error' && (!u || /jeu-engrenages|cartes\/paquet/.test(u))) erreurs.push('console.error : ' + m.text());
  });
  // les polices viennent d'un autre site : on ne dépend pas du réseau pour l'essai
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) {
    var u = r.request().url(), f = POLICES && path.join(POLICES, /googleapis/.test(u) ? 'baloo.css' : path.basename(u.split('?')[0]));
    if (f && fs.existsSync(f)) r.fulfill({ status: 200, contentType: /css$/.test(f) ? 'text/css' : 'font/woff2', headers: { 'Access-Control-Allow-Origin': '*' }, body: fs.readFileSync(f) });
    else r.fulfill({ status: 200, contentType: 'text/css', body: '' });
  });
  if (o.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.fulfill({ status: 404, body: 'absent' }); });
  if (o.init) await page.addInitScript(o.init);
  if (o.memo !== undefined) await page.addInitScript(function (a) { try { if (!sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', '1'); localStorage.setItem(a.cle, a.m); } } catch (e) { /* mémoire interdite */ } },
    { cle: CLE, m: typeof o.memo === 'string' ? o.memo : JSON.stringify(o.memo) });
  var j = { ctx: ctx, page: page, erreurs: erreurs, taille: t, calme: !!o.calme, base: base,
    erreursJeu: function () { return erreurs.filter(function (e) { return !(o.sansPaquet && /Failed to load resource/.test(e)); }); } };
  j.cdp = await ctx.newCDPSession(page);
  if (!o.sansAller) { await page.goto(base + JEU); await pret(page); }
  return j;
}
async function pret(page) {
  await page.waitForFunction(function () { return window.__atelier && document.body.dataset.ecran === 'accueil' && document.querySelector('#decor > *'); });
  await page.evaluate(function () { return document.fonts && document.fonts.ready.then(function () { return 1; }); });
}
// « Défi suivant » : le bandeau vient d'apparaître, le jeu ignore un toucher trop précoce (doigt qui traînait là)
async function suivant(j) { await pause(j.page, 450); await toucher(j, '#suivant'); }
function pause(page, ms) { return page.waitForTimeout(ms); }
function nomTaille(t) { return t[0] + 'x' + t[1]; }
async function capture(j, nom) {
  if (!CAPTURES) return;
  fs.mkdirSync(CAPTURES, { recursive: true });
  await j.page.screenshot({ path: path.join(CAPTURES, nomTaille(j.taille) + '-' + nom + '.png') });
}

/* ───────── les doigts ───────── */
async function milieu(page, sel) {
  var b = await page.evaluate(function (s) { var e = document.querySelector(s); if (!e) return null; var r = e.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2, w: r.width, h: r.height }; }, sel);
  if (!b) throw new Error('introuvable : ' + sel);
  return b;
}
async function toucher(j, sel) { var m = await milieu(j.page, sel); await j.page.touchscreen.tap(m.x, m.y); }
async function touche(j, type, points) { await j.cdp.send('Input.dispatchTouchEvent', { type: type, touchPoints: points.map(function (p, i) { return { x: Math.round(p.x), y: Math.round(p.y), id: i }; }) }); }
// glisse un doigt de « de » à « vers » ; o.annule : le système annule le geste ; o.tient : ne relâche pas
async function glisser(j, de, vers, o) {
  o = o || {};
  var n = o.pas || 12;
  await touche(j, 'touchStart', [de]);
  for (var i = 1; i <= n; i++) { await touche(j, 'touchMove', [{ x: de.x + (vers.x - de.x) * i / n, y: de.y + (vers.y - de.y) * i / n }]); await pause(j.page, 16); }
  if (o.tient) return;
  await pause(j.page, 30);
  await touche(j, o.annule ? 'touchCancel' : 'touchEnd', []);
}
function etat(page) {
  return page.evaluate(function () {
    var e = window.__atelier.etat(), c = document.getElementById('consigne');
    e.ecran = document.body.dataset.ecran; e.consigne = c.textContent; e.classe = c.className; e.titre = document.getElementById('titre').textContent;
    e.bandeau = !document.getElementById('bandeau').hidden; e.lecon = document.getElementById('lecon').textContent;
    if (e.reponse === undefined && e.question) e.reponse = e.question.reponse;
    return e;
  });
}
function ouPiece(page, k) { return milieu(page, '#scene .piece[data-k="' + k + '"] > .touche'); }
function ouTrou(page, id) {       // le milieu de la place, à l'écran (la barre de la balançoire penche : on demande au jeu où elle est)
  return page.evaluate(function (id) {
    var t = window.__atelier.etat().trous.filter(function (x) { return x.id === id; })[0], s = document.getElementById('scene');
    var p = new DOMPoint(t.x, t.y).matrixTransform(s.getScreenCTM()); return { x: p.x, y: p.y };
  }, id);
}
// pose la pièce k à la place id ; façon : 'glisse' (glisser-déposer) ou 'touche' (toucher la pièce, puis la place)
async function poser(j, k, id, facon) {
  var page = j.page, a = await ouPiece(page, k), b = await ouTrou(page, id);
  if (facon === 'touche') {
    var avant = JSON.stringify((await etat(page)).pose);
    await page.touchscreen.tap(a.x, a.y); await pause(page, 60);
    var e = await etat(page);
    if (JSON.stringify(e.pose) !== avant || e.fautes) return;        // une seule place libre : la pièce y va toute seule (ou elle est refusée)
    await page.touchscreen.tap(b.x, b.y);
  } else await glisser(j, a, { x: b.x, y: b.y + 8 });
  await pause(page, 60);
}
function attendre(page, f, arg, ms) { return page.waitForFunction(f, arg, { timeout: ms || 15000 }); }
function attendreFini(page) { return attendre(page, function () { return window.__atelier.etat().fini && !document.getElementById('bandeau').hidden; }); }

/* ───────── ce qu'on vérifie à chaque écran ───────── */
function examen(min) {
  var W = innerWidth, H = innerHeight, soucis = [], petites = [];
  function vu(e) { if (!e || e.closest('[hidden]')) return false; var s = getComputedStyle(e); if (s.display === 'none' || s.visibility === 'hidden') return false; var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; }
  function nom(e) { return (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.getAttribute('class') ? '.' + String(e.getAttribute('class')).split(' ')[0] : '')) + (e.dataset && (e.dataset.id || e.dataset.k || e.dataset.v || e.dataset.age) ? '[' + (e.dataset.id || e.dataset.k || e.dataset.v || e.dataset.age) + ']' : ''); }
  var final = document.body.dataset.ecran === 'final';
  if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1) soucis.push('la page déborde (' + document.documentElement.scrollWidth + 'x' + document.documentElement.scrollHeight + ')');
  Array.prototype.forEach.call(document.querySelectorAll('a, button'), function (e) {
    if (!vu(e)) return;
    if (final && !e.closest('#final') && !e.closest('#barre')) return;       // sous le voile
    var r = e.getBoundingClientRect();
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) soucis.push(nom(e) + ' sort de l’écran');
    if (r.width < min - 0.5 || r.height < min - 0.5) soucis.push(nom(e) + ' : cible de ' + Math.round(r.width) + 'x' + Math.round(r.height) + ' px');
  });
  // les textes : rien de coupé
  ['#titre', '#consigne', '#lecon', '#suivant', '#num', '.rep', '.age b', '.age .quoi', 'h1', '.enseigne .histoire', '#mot-fin', '.carte h2', '#paquet span', '.choix-fin > *'].forEach(function (s) {
    Array.prototype.forEach.call(document.querySelectorAll(s), function (e) {
      if (!vu(e)) return;
      // coupé = l'encre du texte dépasse d'une boîte qui rogne (overflow autre que visible), ou les lignes débordent en largeur
      var g = document.createRange(); g.selectNodeContents(e); var rt = g.getBoundingClientRect(), c = e;
      while (c && c !== document.body && getComputedStyle(c).overflow === 'visible') c = c.parentElement;
      var rc = c && c !== document.body ? c.getBoundingClientRect() : { left: 0, top: 0, right: W, bottom: H };
      if (rt.left < rc.left - 1 || rt.right > rc.right + 1 || rt.bottom > rc.bottom + 3 || rt.top < rc.top - 3 || e.scrollWidth > e.clientWidth + 1) soucis.push(nom(e) + ' : texte coupé');
      // deux blocs de texte voisins ne doivent pas se marcher dessus
      var v = e.nextElementSibling; if (v && vu(v) && /^(P|H1|H2|SPAN|B)$/.test(v.tagName) && getComputedStyle(e).display === 'block') { var rv = v.getBoundingClientRect(), re = e.getBoundingClientRect(); if (re.bottom > rv.top + 2 && re.top < rv.top) soucis.push(nom(e) + ' chevauche le texte suivant'); }
      var r = e.getBoundingClientRect(); if (r.left < -1 || r.right > W + 1 || r.top < -1 || r.bottom > H + 1) soucis.push(nom(e) + ' : texte hors de l’écran');
    });
  });
  ['#accueil', '.carte'].forEach(function (s) { var e = document.querySelector(s); if (vu(e) && e.scrollHeight > e.clientHeight + 1) soucis.push(s + ' : il faut faire défiler (' + e.scrollHeight + ' > ' + e.clientHeight + ')'); });
  var jeu = document.getElementById('jeu');
  if (vu(jeu) && !final) {
    var rj = jeu.getBoundingClientRect(), sc = document.getElementById('scene'), rs = sc.getBoundingClientRect();
    ['#fiche', '#zone', '#choix', '#bandeau'].forEach(function (s) { var e = document.querySelector(s); if (!vu(e)) return; var r = e.getBoundingClientRect(); if (r.left < rj.left - 1 || r.right > rj.right + 1 || r.top < rj.top - 1 || r.bottom > rj.bottom + 1) soucis.push(s + ' dépasse du plan de travail'); });
    var vb = sc.viewBox.baseVal, ech = Math.min(rs.width / vb.width, rs.height / vb.height);
    if (ech * 1000 < 300) soucis.push('la scène est écrasée (' + Math.round(ech * 1000) + ' px de large)');
    var ox = rs.left + (rs.width - vb.width * ech) / 2, oy = rs.top + (rs.height - vb.height * ech) / 2;        // la scène dessinée, centrée dans sa zone
    Array.prototype.forEach.call(sc.querySelectorAll('text'), function (t) {
      if (!t.textContent || !vu(t)) return; var r = t.getBoundingClientRect();
      if (r.left < ox - 2 || r.right > ox + vb.width * ech + 2 || r.top < oy - 2 || r.bottom > oy + vb.height * ech + 2) soucis.push('texte « ' + t.textContent + ' » hors de la scène');
      if (r.height < 9) petites.push('texte « ' + t.textContent + ' » de ' + Math.round(r.height) + ' px de haut');
    });
    // les cibles de la scène : pièces du tiroir, places, roues à toucher
    Array.prototype.forEach.call(sc.querySelectorAll('.piece > .touche, .trou > .touche, .trou.fiche > .anneau, .roue-fixe.reponse'), function (e) {
      if (!vu(e)) return;
      var r = e.getBoundingClientRect(), p = e.closest('.piece, .trou, .roue-fixe');
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) soucis.push(nom(p) + ' sort de l’écran');
      if (r.width < min - 0.5 || r.height < min - 0.5) petites.push(nom(p) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height));
    });
    // le bandeau de réussite ne doit pas cacher la roue ou la machine qu'on vient de réparer
    var b = document.getElementById('bandeau');
    if (vu(b)) { var rb = b.getBoundingClientRect(), bas = oy + 500 * ech, couvert = Math.max(0, Math.min(rb.bottom, bas) - Math.max(rb.top, oy)); if (couvert > 0.30 * 500 * ech) soucis.push('le bandeau cache plus du tiers de la machine'); }
  }
  return { soucis: soucis, petites: petites };
}
async function verifier(j, nom) {
  var r = await j.page.evaluate(examen, MIN);
  ok(!r.soucis.length, nomTaille(j.taille) + ' ' + nom + ' : ' + r.soucis.join(' ; '));
  // dans la scène (un dessin à l'échelle) : exigé sur tablette ; sur un téléphone on le signale sans refuser
  if (Math.min(j.taille[0], j.taille[1]) >= 700) ok(!r.petites.length, nomTaille(j.taille) + ' ' + nom + ' : cibles ou textes trop petits dans la scène : ' + r.petites.join(', '));
  else if (r.petites.length) note('téléphone ' + nomTaille(j.taille) + ' — ' + nom.replace(/ \((départ|réussi)\)/, '') + ' : dans la scène, ' + r.petites.join(', '));
  ok(!j.erreursJeu().length, nomTaille(j.taille) + ' ' + nom + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  j.erreurs.length = 0;
}

/* ───────── jouer juste ───────── */
// résout le défi affiché ; facon : 'glisse' ou 'touche' ; renvoie l'état de départ
async function resoudre(j, facon) {
  var page = j.page, e = await etat(page);
  if (e.question) {
    if (/sens|tours/.test(e.question.type)) await toucher(j, '#choix .rep[data-v="' + e.reponse + '"]');
    else { var m = await milieu(page, '#scene .roue-fixe[data-id="' + e.reponse + '"] .rot'); await page.touchscreen.tap(m.x, m.y); }
  } else {
    var ids = Object.keys(e.solution);
    for (var i = 0; i < ids.length; i++) {
      var k = e.solution[ids[i]];
      if (typeof e.pieces[k].def === 'number') {           // deux roues pareilles : n'importe laquelle encore au tiroir
        var libre = (await etat(page)).pieces.filter(function (p) { return !p.lieu && p.def === e.pieces[k].def; })[0]; k = libre.k;
      }
      await poser(j, k, ids[i], facon);
    }
  }
  return e;
}
// joue tous les défis d'un âge, de l'accueil jusqu'à l'écran final
async function parcours(nav, base, taille, age, o) {
  o = o || {};
  var j = await ouvrir(nav, base, { taille: taille, calme: o.calme, init: o.init, sansPaquet: o.sansPaquet, memo: o.memo });
  var page = j.page, nomT = (o.nom || 'parcours') + ' ' + age + ' ans';
  if (age === '4') { await verifier(j, 'accueil'); await capture(j, 'accueil'); }
  await toucher(j, '.age[data-age="' + age + '"]');
  await attendre(page, function () { return document.body.dataset.ecran === 'jeu'; });
  var n = await page.evaluate(function (a) { return window.Defis[a].length; }, age), vus = [];
  if (o.court) n = Math.min(n, o.court);                 // un parcours écourté suffit pour certaines pannes
  for (var i = 0; i < n; i++) {
    await pause(page, 250);
    var e0 = await etat(page), nomD = nomT + ' défi ' + (i + 1) + ' « ' + e0.titre + ' »';
    ok(e0.num === i && !e0.fini, nomD + ' : on devrait être au défi ' + (i + 1) + ' (on est au ' + (e0.num + 1) + ')');
    ok(e0.consigne.length > 10, nomD + ' : pas de consigne');
    await verifier(j, nomD + ' (départ)'); await capture(j, age + '-' + ('0' + (i + 1)).slice(-2) + '-a-depart');
    var facon = o.facon || ((i + (age === '4' ? 0 : 1)) % 2 ? 'touche' : 'glisse');
    await resoudre(j, facon);
    if (!e0.question && CAPTURES) { await pause(page, 900); await capture(j, age + '-' + ('0' + (i + 1)).slice(-2) + '-b-tourne'); }
    try { await attendreFini(page); } catch (x) { ok(false, nomD + ' : la bonne réponse ne fait pas gagner (' + facon + ') — ' + JSON.stringify((await etat(page)).pose)); break; }
    var e1 = await etat(page);
    ok(e1.lecon.length > 15, nomD + ' : rien à retenir à la fin'); vus.push(e1.lecon);
    await pause(page, 450);
    await verifier(j, nomD + ' (réussi)'); await capture(j, age + '-' + ('0' + (i + 1)).slice(-2) + '-c-reussi');
    await suivant(j);
    await pause(page, 150);
  }
  if (o.court) { if (o.fin) await o.fin(j); ok(!j.erreursJeu().length, nomT + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | ')); await j.ctx.close(); return; }
  try { await attendre(page, function () { return document.body.dataset.ecran === 'final'; }, null, 4000); } catch (x) { ok(false, nomT + ' : pas d’écran final'); }
  await pause(page, 700);
  await verifier(j, nomT + ' (final)'); await capture(j, age + '-final');
  var m = await page.evaluate(function (c) { try { return JSON.parse(localStorage.getItem(c)); } catch (e) { return null; } }, CLE);
  if (!o.sansMemoire) ok(m && m.fait && m.fait[age] && m.fait[age].filter(Boolean).length === n, nomT + ' : la sauvegarde ne compte pas ' + n + ' défis réussis');
  if (o.fin) await o.fin(j);
  await j.ctx.close();
}

/* ───────── les erreurs : chaque mauvaise réponse doit être expliquée, jamais récompensée ───────── */
function mauvaisesPoses() {             // dans la page : les poses d'une seule pièce qui ne gagnent pas (une par valeur de pièce et par place)
  var e = window.__atelier.etat(), d = e.defi || window.Defis.lire(window.Defis[e.age][e.num]), res = [], vus = {};
  d.trous.forEach(function (t) {
    d.tiroir.forEach(function (p, k) {
      var cle = t.id + '/' + JSON.stringify(p); if (vus[cle]) return; vus[cle] = 1;
      var pose = {}; pose[t.id] = k; var jg = window.Sim.juge(d, pose);
      if (jg.gagne) return;
      var s = d.solution[t.id], partiel = s !== undefined && JSON.stringify(d.tiroir[s]) === JSON.stringify(p) && Object.keys(d.solution).length > 1;      // la bonne pièce à la bonne place, mais il en manque
      res.push({ k: k, id: t.id, refus: !!(jg.sim && jg.sim.chevauche.length), partiel: partiel, quoi: typeof p === 'number' ? p + ' dents' : JSON.stringify(p) });
    });
  });
  return { poses: res, genre: d.genre, machine: d.machine || '', nTrous: d.trous.length, nPieces: d.tiroir.length };
}
var VAGUE = /^(essaie encore|non|raté|perdu|dommage)[ .!…]*$/i;
async function erreursDefi(j, age, i, journal) {
  await pause(j.page, 250);
  var page = j.page, e0 = await etat(page), nomD = 'erreurs ' + age + ' ans défi ' + (i + 1) + ' « ' + e0.titre + ' »';
  function juge(e, quoi, refus) {
    ok(!e.fini && !e.verrou && !e.bandeau, nomD + ' : ' + quoi + ' fait gagner');
    var explique = e.consigne !== e0.consigne && e.consigne.length >= 25 && !VAGUE.test(e.consigne);
    ok(explique, nomD + ' : ' + quoi + ' → pas d’explication (« ' + e.consigne + ' »)');
    journal.push(age + ' ans, ' + (i + 1) + '. ' + e0.titre + ' — ' + quoi + ' → « ' + e.consigne + ' »' + (refus ? ' (pose refusée)' : ''));
  }
  if (e0.question) {
    var q = e0.question, faux = [];
    if (q.type === 'sens') faux = [e0.reponse === 'horaire' ? 'antihoraire' : 'horaire'];
    else if (q.type === 'tours') faux = q.choix.filter(function (c) { return c !== e0.reponse; });
    else faux = await page.evaluate(function (r) { return Array.prototype.map.call(document.querySelectorAll('#scene .roue-fixe'), function (g) { return g.dataset.id; }).filter(function (x) { return x !== r; }); }, e0.reponse);
    for (var f = 0; f < faux.length; f++) {
      if (/sens|tours/.test(q.type)) await toucher(j, '#choix .rep[data-v="' + faux[f] + '"]');
      else { var m = await milieu(page, '#scene .roue-fixe[data-id="' + faux[f] + '"] .rot'); await page.touchscreen.tap(m.x, m.y); }
      await pause(page, 250);
      juge(await etat(page), 'la réponse fausse « ' + faux[f] + ' »');
      if (q.type !== 'sens') { await pause(page, q.type === 'tours' ? 6500 : 300); }
    }
    if (q.type === 'tours' || q.type === 'sens') { await toucher(j, '#refaire'); await pause(page, 500); }
    return;
  }
  var r = await page.evaluate(mauvaisesPoses);
  ok(r.poses.length > 0 || r.nPieces <= 1, nomD + ' : aucune erreur possible avec une pièce — le défi se réussit tout seul');
  if (!r.poses.length) note(age + ' ans défi ' + (i + 1) + ' « ' + e0.titre + ' » : une seule pièce, une seule place — aucune erreur possible (défi d’apprentissage du geste)');
  var faites = 0;
  for (var p = 0; p < r.poses.length && faites < 9; p++) {
    var x = r.poses[p];
    await poser(j, x.k, x.id, p % 2 ? 'touche' : 'glisse');
    await pause(page, 500);
    var e = await etat(page);
    if (x.refus) ok(e.pose[x.id] === undefined, nomD + ' : ' + x.quoi + ' sur ' + x.id + ' devrait être refusée (elle chevauche)');
    if (x.partiel) { ok(!e.fautes && e.classe !== 'dit' && !e.fini, nomD + ' : ' + x.quoi + ' sur ' + x.id + ' est un bon début, pas une faute (« ' + e.consigne + ' »)'); journal.push(age + ' ans, ' + (i + 1) + '. ' + e0.titre + ' — bon début : ' + x.quoi + ' sur ' + x.id + ' → « ' + e.consigne + ' »'); }
    else juge(e, x.quoi + ' sur ' + x.id, x.refus);
    faites++;
    await toucher(j, '#refaire'); await pause(page, 500);
  }
}
async function sceneErreurs(nav, base) {
  var journal = [];
  for (var age of ['4', '7']) {
    var j = await ouvrir(nav, base, { taille: [1180, 820] });
    await toucher(j, '.age[data-age="' + age + '"]');
    var n = await j.page.evaluate(function (a) { return window.Defis[a].length; }, age);
    for (var i = 0; i < n; i++) {
      await pause(j.page, 500);
      await erreursDefi(j, age, i, journal);
      await resoudre(j, 'glisse'); await attendreFini(j.page); await suivant(j);
    }
    ok(!j.erreursJeu().length, 'erreurs ' + age + ' ans : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
  if (AIDES) { dit('\n— les aides rencontrées —'); journal.forEach(function (l) { dit('  ' + l); }); }
  return journal;
}
// des montages faux à plusieurs roues, à 7 ans : coincé, mauvais sens, mauvaise vitesse — l'aide doit dire pourquoi
async function sceneMontages(nav, base) {
  var j = await ouvrir(nav, base, { taille: [1180, 820], memo: { muet: false, fait: { '4': [], '7': [1, 1, 1, 1, 1, 1, 1, 1, 1, 1] } } }), page = j.page, journal = [];
  await toucher(j, '.age[data-age="7"]'); await pause(page, 500);
  // cas : [numéro du défi, comment choisir les roues d'après le tiroir, ce que l'aide doit dire, nom]
  function deux(t, f) { return t.filter(function (x, i) { return t.indexOf(x) !== i; })[0]; }           // la taille présente deux fois
  var CAS = [
    [2, function () { return [['h2', 15], ['h3', 15]]; }, /envers/i, 'le chemin à quatre roues'],
    [2, function () { return [['h2', 15], ['h3', 15], ['h1', 20]]; }, /coinc/i, 'les deux chemins à la fois'],
    [4, function (t) { return [['hM', Math.max.apply(null, t)], ['hT', Math.min.apply(null, t)]]; }, /plus vite/i, 'la grande roue entraîne la petite'],
    [4, function (t) { return [['hM', deux(t)], ['hT', deux(t)]]; }, /aussi vite/i, 'deux roues pareilles'],
    [8, function () { return [['h1', 20], ['h3', 10]]; }, /coinc/i, 'trois roues en triangle'],
    [8, function () { return [['h2', 15]]; }, /relie-la au moteur/i, 'la bonne roue posée avant celle qui l’entraîne (pas une faute)'],
    [9, function () { return [['r2', 10], ['r3', 10]]; }, /cogne|place/i, 'deux roues trop serrées sur le rail'],
    [9, function (t, d) { return d.but.rapport > 0.4 ? [['r2', 10], ['r4', 10], ['r7', 20]] : null; }, /envers/i, 'bonne vitesse, mauvais sens (quatre roues)'],
    [9, function (t, d) { return d.but.rapport < 0.4 ? [['r3', 20], ['r6', 10]] : null; }, /aussi vite/i, 'bon sens, mauvaise vitesse']
  ];
  for (var c = 0; c < CAS.length; c++) {
    var cas = CAS[c];
    await toucher(j, '#etapes .etape:nth-child(' + (cas[0] + 1) + ')'); await pause(page, 450);
    await toucher(j, '#refaire'); await pause(page, 450);
    var e0 = await etat(page), liste = cas[1](e0.defi.tiroir, e0.defi), faisable = true, fautes0 = e0.fautes;
    if (!liste) continue;
    for (var k = 0; k < liste.length && faisable; k++) {
      var e = await etat(page), p = e.pieces.filter(function (x) { return !x.lieu && x.def === liste[k][1]; })[0];
      if (!p || !e.trous.some(function (t) { return t.id === liste[k][0]; })) { faisable = false; break; }
      await poser(j, p.k, liste[k][0], k % 2 ? 'touche' : 'glisse'); await pause(page, 450);
    }
    if (!faisable) { note('montage « ' + cas[3] + ' » : pas jouable avec la présentation tirée'); continue; }
    var e1 = await etat(page);
    ok(!e1.verrou && !e1.fini, 'montage « ' + cas[3] + ' » (défi ' + (cas[0] + 1) + ') : ne doit pas gagner');
    if (cas[2]) ok(cas[2].test(e1.consigne), 'montage « ' + cas[3] + ' » (défi ' + (cas[0] + 1) + ') : l’aide n’explique pas (« ' + e1.consigne + ' »)');
    else ok(e1.consigne !== e0.consigne && e1.consigne.length > 40, 'montage « ' + cas[3] + ' » (défi ' + (cas[0] + 1) + ') : pas d’explication (« ' + e1.consigne + ' »)');
    if (/pas une faute/.test(cas[3])) ok(e1.fautes === fautes0 && e1.classe !== 'dit', 'montage « ' + cas[3] + ' » : compté comme une faute');
    journal.push('7 ans, ' + (cas[0] + 1) + '. ' + e1.titre + ' — ' + cas[3] + ' → « ' + e1.consigne + ' »');
    await capture(j, 'montage-' + c);
  }
  ok(!j.erreursJeu().length, 'montages : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
  if (AIDES) journal.forEach(function (l) { dit('  ' + l); });
}
// le coup de pouce : après des erreurs répétées (ou la lampe), le jeu montre quoi faire — et ça marche
async function sceneCoupDePouce(nav, base) {
  for (var age of ['4', '7']) {
    var j = await ouvrir(nav, base, { taille: [1024, 768] }), page = j.page;
    await toucher(j, '.age[data-age="' + age + '"]'); await pause(page, 500);
    await toucher(j, '#suivant').catch(function () {});               // bandeau caché : ne doit rien faire
    await toucher(j, '#etapes .etape:nth-child(2)'); await pause(page, 200);
    ok((await etat(page)).num === 0, 'coup de pouce ' + age + ' ans : un défi pas encore ouvert ne doit pas s’ouvrir');
    await resoudre(j, 'glisse'); await attendreFini(page); await suivant(j); await pause(page, 500);
    if (age === '4') { await resoudre(j, 'glisse'); await attendreFini(page); await suivant(j); await pause(page, 500); }
    await toucher(j, '#coup-de-pouce'); await pause(page, 500);
    var ind = await page.evaluate(function () { return document.querySelectorAll('#scene .indice').length; });
    var e = await etat(page);
    if (e.question) ok(e.consigne !== '' && e.classe === 'dit', 'coup de pouce ' + age + ' ans : la lampe ne dit rien sur une question');
    else ok(ind >= 2, 'coup de pouce ' + age + ' ans : la lampe ne montre ni la pièce ni la place (' + ind + ')');
    await capture(j, 'coup-de-pouce-' + age);
    await toucher(j, '#refaire'); await pause(page, 500);
    await resoudre(j, 'touche'); await attendreFini(page);
    ok(!j.erreursJeu().length, 'coup de pouce ' + age + ' ans : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
}

/* ───────── les gestes brusques ───────── */
async function sceneDoubleToucher(nav, base) {
  var j = await ouvrir(nav, base, { taille: [1180, 820] }), page = j.page;
  var a = await milieu(page, '.age[data-age="4"]');
  await page.touchscreen.tap(a.x, a.y); await page.touchscreen.tap(a.x, a.y); await pause(page, 400);
  var e = await etat(page);
  ok(e.ecran === 'jeu' && e.num === 0 && !Object.keys(e.pose).length && !e.fautes, 'double toucher sur « 4 ans » : le défi 1 doit s’ouvrir, intact (défi ' + (e.num + 1) + ', pose ' + JSON.stringify(e.pose) + ')');
  for (var i = 0; i < 3; i++) {
    await resoudre(j, 'glisse'); await attendreFini(page); await pause(page, 500);
    var s = await milieu(page, '#suivant');
    await page.touchscreen.tap(s.x, s.y); await pause(page, 40); await page.touchscreen.tap(s.x, s.y); await pause(page, 30); await page.touchscreen.tap(s.x, s.y);
    await pause(page, 500);
    e = await etat(page);
    ok(e.num === i + 1 && !Object.keys(e.pose).length && !e.fautes && !e.fini && !e.verrou, 'triple toucher sur « Défi suivant » (défi ' + (i + 1) + ') : on doit arriver au défi ' + (i + 2) + ', intact (défi ' + (e.num + 1) + ', pose ' + JSON.stringify(e.pose) + ', fautes ' + e.fautes + ')');
  }
  // double toucher sur une pièce, sur une réponse, sur le son
  await toucher(j, '#son'); await toucher(j, '#son');
  ok(await page.getAttribute('#son', 'aria-pressed') === 'false', 'double toucher sur le son : il doit rester allumé');
  ok(!j.erreursJeu().length, 'double toucher : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
}
async function sceneDeuxDoigts(nav, base) {
  var j = await ouvrir(nav, base, { taille: [1180, 820] }), page = j.page;
  await toucher(j, '.age[data-age="4"]'); await pause(page, 500);
  for (var i = 0; i < 2; i++) { await resoudre(j, 'glisse'); await attendreFini(page); await suivant(j); await pause(page, 500); }
  // défi 3 : trois roues au tiroir. Deux doigts en prennent deux et les promènent en même temps.
  var e = await etat(page), a = await ouPiece(page, 0), b = await ouPiece(page, 1), t = await ouTrou(page, e.trous[0].id);
  await touche(j, 'touchStart', [a]); await touche(j, 'touchStart', [a, b]);
  for (var k = 1; k <= 14; k++) { await touche(j, 'touchMove', [{ x: a.x + (t.x - 200 - a.x) * k / 14, y: a.y + (t.y - 150 - a.y) * k / 14 }, { x: b.x + (t.x + 200 - b.x) * k / 14, y: b.y + (t.y - 150 - b.y) * k / 14 }]); await pause(page, 16); }
  var tenues = await page.evaluate(function () { return document.querySelectorAll('#scene .piece.tenue').length; });
  ok(tenues === 1, 'deux doigts : une seule roue à la fois doit suivre (' + tenues + ')');
  await capture(j, 'deux-doigts');
  await touche(j, 'touchEnd', [b]); await pause(page, 30); await touche(j, 'touchEnd', []);
  await pause(page, 500);
  e = await etat(page);
  var tenues2 = await page.evaluate(function () { return document.querySelectorAll('#scene .piece.tenue, #scene .trou.vise').length; });
  ok(tenues2 === 0 && !e.fini, 'deux doigts : après le geste, plus rien ne doit être tenu ni visé (' + tenues2 + ')');
  // le deuxième doigt lâché en premier, puis le premier : rien de coincé, on peut finir le défi
  await touche(j, 'touchStart', [a]); await touche(j, 'touchStart', [a, { x: 600, y: 300 }]);
  await touche(j, 'touchMove', [{ x: a.x + 60, y: a.y - 80 }, { x: 640, y: 320 }]); await pause(page, 30);
  await touche(j, 'touchEnd', [{ x: 640, y: 320 }]); await pause(page, 30); await touche(j, 'touchEnd', []);
  await pause(page, 400);
  await toucher(j, '#refaire'); await pause(page, 500);
  await resoudre(j, 'glisse');
  try { await attendreFini(page); } catch (x) { ok(false, 'deux doigts : le défi ne peut plus être réussi ensuite'); }
  ok(!j.erreursJeu().length, 'deux doigts : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
}
async function sceneDoigtPerdu(nav, base) {
  for (var taille of [[1180, 820], [390, 844]]) {
    var j = await ouvrir(nav, base, { taille: taille }), page = j.page, nomT = nomTaille(taille);
    await toucher(j, '.age[data-age="7"]'); await pause(page, 500);
    var a = await ouPiece(page, 0);
    // le doigt sort de l'écran et relâche dehors
    await glisser(j, a, { x: taille[0] + 60, y: -40 }); await pause(page, 450);
    var e = await etat(page), p = e.pieces[0];
    ok(!p.lieu && !Object.keys(e.pose).length, nomT + ' doigt sorti de l’écran : la roue doit revenir au tiroir');
    var b = await ouPiece(page, 0);
    ok(Math.abs(b.x - a.x) < 3 && Math.abs(b.y - a.y) < 3, nomT + ' doigt sorti de l’écran : la roue n’est pas revenue à sa place (' + Math.round(b.x) + ',' + Math.round(b.y) + ' au lieu de ' + Math.round(a.x) + ',' + Math.round(a.y) + ')');
    // geste annulé par le système (appel, geste du système…) au-dessus d'une place
    var t = await ouTrou(page, e.trous[0].id);
    await glisser(j, a, t, { annule: true }); await pause(page, 450);
    e = await etat(page);
    ok(!Object.keys(e.pose).length, nomT + ' geste annulé : la roue ne doit pas être posée');
    ok(await page.evaluate(function () { return !document.querySelector('#scene .piece.tenue, #scene .trou.vise'); }), nomT + ' geste annulé : une pièce reste « tenue » ou une place « visée »');
    // doigt qui glisse sur un bouton puis s'en va : rien ne se passe
    var r = await milieu(page, '#refaire');
    await glisser(j, r, { x: r.x - 200, y: r.y + 200 }); await pause(page, 200);
    // puis on joue normalement
    await resoudre(j, 'glisse');
    try { await attendreFini(page); } catch (x) { ok(false, nomT + ' après un doigt perdu : le défi ne peut plus être réussi'); }
    // doigt posé pendant la fête, sur la scène verrouillée
    await glisser(j, a, t); await pause(page, 200);
    ok((await etat(page)).fini, nomT + ' : toucher la scène après la réussite ne doit rien défaire');
    ok(!j.erreursJeu().length, nomT + ' doigt perdu : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
}
// tourner la tablette en pleine partie : les pièces posées restent posées, rien ne sort de l'écran
async function sceneRotation(nav, base) {
  var j = await ouvrir(nav, base, { taille: [1180, 820], memo: { muet: false, fait: { '4': [1, 1, 1, 1, 1, 1, 1, 1, 1], '7': [] } } }), page = j.page;
  await toucher(j, '.age[data-age="4"]'); await pause(page, 500);
  var e = await etat(page), ids = Object.keys(e.solution);
  await poser(j, e.solution[ids[0]], ids[0], 'glisse'); await pause(page, 500);
  await page.setViewportSize({ width: 820, height: 1180 }); j.taille = [820, 1180]; await pause(page, 600);
  var e2 = await etat(page);
  ok(e2.pose[ids[0]] !== undefined, 'rotation : la roue posée doit rester posée');
  await verifier(j, 'rotation (portrait)'); await capture(j, 'rotation');
  await page.setViewportSize({ width: 844, height: 390 }); j.taille = [844, 390]; await pause(page, 600);
  await verifier(j, 'rotation (téléphone couché)');
  for (var i = 1; i < ids.length; i++) await poser(j, e.solution[ids[i]], ids[i], 'glisse');
  try { await attendreFini(page); } catch (x) { ok(false, 'rotation : le défi ne peut plus être réussi après avoir tourné l’écran'); }
  await j.ctx.close();
}

/* ───────── les pannes ───────── */
async function sceneSauvegardes(nav, base) {
  var CAS = { 'JSON invalide': '{"fait":{"4":[1,1', 'null': 'null', 'tableau': '[]', 'nombre': '42', 'texte': '"bonjour"', 'fait nul': '{"fait":null,"muet":"oui"}',
    'fait texte': '{"fait":{"4":"tout","7":{"0":1}},"muet":0}', 'valeurs absurdes': JSON.stringify({ muet: 'non', fait: { '4': [-5, 'x', null, 1e99, {}, [], true], '7': [1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1] } }),
    'tableau géant': '{"fait":{"4":[' + new Array(50001).join('1,') + '1],"7":[]}}', 'vide': '' };
  for (var nom of Object.keys(CAS)) {
    var j = await ouvrir(nav, base, { taille: [1024, 768], memo: CAS[nom] }), page = j.page;
    for (var age of ['4', '7']) {
      await toucher(j, '.age[data-age="' + age + '"]'); await pause(page, 500);
      var e = await etat(page), n = await page.evaluate(function (a) { return window.Defis[a].length; }, age);
      ok(e.ecran === 'jeu' && e.num >= 0 && e.num < n && e.titre, 'sauvegarde « ' + nom + ' » ' + age + ' ans : le jeu doit ouvrir un défi (défi ' + (e.num + 1) + ')');
      var etapes = await page.evaluate(function () { return document.querySelectorAll('#etapes .etape').length; });
      ok(etapes === n, 'sauvegarde « ' + nom + ' » : ' + etapes + ' étapes affichées pour ' + n + ' défis');
      await resoudre(j, 'glisse');
      try { await attendreFini(page); } catch (x) { ok(false, 'sauvegarde « ' + nom + ' » ' + age + ' ans : le défi ne se réussit pas'); }
      await toucher(j, '#maison'); await pause(page, 250);
    }
    var m = await page.evaluate(function (c) { var t = localStorage.getItem(c); try { return { n: t.length, m: JSON.parse(t) }; } catch (e) { return null; } }, CLE);
    ok(m && m.m && Array.isArray(m.m.fait['4']) && Array.isArray(m.m.fait['7']) && typeof m.m.muet === 'boolean', 'sauvegarde « ' + nom + ' » : après une partie, la sauvegarde doit être saine');
    ok(m && m.n < 400, 'sauvegarde « ' + nom + ' » : la sauvegarde réécrite reste démesurée (' + (m && m.n) + ' caractères)');
    ok(!j.erreursJeu().length, 'sauvegarde « ' + nom + ' » : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
}
async function sceneMemoireInterdite(nav, base) {
  var CAS = {
    'localStorage qui lève une exception': function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('interdit', 'SecurityError'); } }); },
    'localStorage pleine (setItem lève)': function () { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; },
    'localStorage absente': function () { Object.defineProperty(window, 'localStorage', { value: undefined }); },
    'getItem lève': function () { Storage.prototype.getItem = function () { throw new Error('cassé'); }; }
  };
  var premier = true;
  for (var nom of Object.keys(CAS)) {
    // le premier cas va jusqu'au bout (écran final, « Rejouer ») ; pour les autres, trois défis suffisent
    await parcours(nav, base, [1024, 768], '4', { nom: nom, init: CAS[nom], sansMemoire: true, court: premier ? 0 : 3, fin: premier ? async function (j) {
      ok(await j.page.evaluate(function () { return document.body.dataset.ecran === 'final'; }), nom + ' : on doit arriver à l’écran final');
      await toucher(j, '#rejouer'); await pause(j.page, 500);
      ok((await etat(j.page)).num === 0, nom + ' : « Rejouer » doit rouvrir le défi 1');
    } : null });
    premier = false;
  }
}
async function sceneRetourRechargement(nav, base) {
  var j = await ouvrir(nav, base, { taille: [1180, 820], sansAller: true }), page = j.page;
  await page.goto(base + 'jeux/'); await page.goto(base + JEU); await pret(page);
  await toucher(j, '.age[data-age="4"]'); await pause(page, 500);
  await resoudre(j, 'glisse'); await attendreFini(page); await suivant(j); await pause(page, 500);
  var e = await etat(page), ids = Object.keys(e.solution);
  await glisser(j, await ouPiece(page, 0), await ouTrou(page, ids[0]), { tient: true });        // le doigt tient encore une roue…
  await page.goBack().catch(function () {}); await pause(page, 500);                               // … et la paume touche « retour »
  await touche(j, 'touchEnd', []).catch(function () {});
  var ou = page.url(), ec = /jeu-engrenages/.test(ou) ? await page.evaluate(function () { return document.body.dataset.ecran; }) : '';
  ok(/jeu-engrenages/.test(ou) && ec === 'accueil', 'bouton retour en pleine partie : on doit revenir à l’accueil du jeu, pas quitter le jeu (on est sur ' + ou.replace(base, '/') + ' ' + ec + ')');
  if (/jeu-engrenages/.test(ou)) {
    await verifier(j, 'après le bouton retour');
    await toucher(j, '.age[data-age="4"]'); await pause(page, 500);
    e = await etat(page);
    ok(e.num === 1 && !e.fini && !Object.keys(e.pose).length, 'après le bouton retour : on reprend au défi 2, propre (défi ' + (e.num + 1) + ')');
    await resoudre(j, 'glisse'); try { await attendreFini(page); } catch (x) { ok(false, 'après le bouton retour : le défi ne se réussit pas'); }
    // la maison ramène à l'accueil ; retour encore : on quitte le jeu vers la liste des jeux
    await toucher(j, '#maison'); await pause(page, 400);
    ok(await page.evaluate(function () { return document.body.dataset.ecran; }) === 'accueil', 'la maison ramène à l’accueil');
    await page.goBack().catch(function () {}); await pause(page, 500);
    ok(/\/jeux\//.test(page.url()), 'retour depuis l’accueil : on doit retrouver la liste des jeux (on est sur ' + page.url().replace(base, '/') + ')');
    await page.goForward().catch(function () {}); await pause(page, 500);
    if (/jeu-engrenages/.test(page.url())) { await pret(page); ok(true, ''); }
  }
  // rechargement en pleine partie, une roue posée et la machine qui tourne
  await page.goto(base + JEU); await pret(page);
  await toucher(j, '.age[data-age="4"]'); await pause(page, 500);
  e = await etat(page);
  ok(e.num === 2, 'rechargement : avant, on est au défi 3 (défi ' + (e.num + 1) + ')');
  var r = await page.evaluate(mauvaisesPoses);
  var x = r.poses.filter(function (p) { return !p.refus; })[0];
  if (x) await poser(j, x.k, x.id, 'glisse');
  await page.reload(); await pret(page);
  await verifier(j, 'après rechargement');
  await toucher(j, '.age[data-age="4"]'); await pause(page, 500);
  e = await etat(page);
  ok(e.num === 2 && !Object.keys(e.pose).length && !e.fautes, 'rechargement en pleine partie : on reprend le défi 3, propre (défi ' + (e.num + 1) + ')');
  await resoudre(j, 'touche'); try { await attendreFini(page); } catch (y) { ok(false, 'après rechargement : le défi ne se réussit pas'); }
  // rechargement pendant la fête : le défi réussi est gardé
  await page.reload(); await pret(page);
  await toucher(j, '.age[data-age="4"]'); await pause(page, 500);
  ok((await etat(page)).num === 3, 'rechargement pendant le bandeau de réussite : le défi réussi doit être gardé');
  // retour, puis en avant, plusieurs fois de suite : jamais d'écran cassé
  await page.goBack().catch(function () {}); await pause(page, 500); await page.goForward().catch(function () {}); await pause(page, 500);
  if (/jeu-engrenages/.test(page.url())) {
    var ec2 = await page.evaluate(function () { var s = document.body.dataset.ecran; return { s: s, jeu: !document.getElementById('jeu').hidden, acc: !document.getElementById('accueil').hidden }; });
    ok((ec2.s === 'accueil') === ec2.acc && (ec2.s !== 'accueil') === ec2.jeu, 'retour puis en avant : écran incohérent ' + JSON.stringify(ec2));
  }
  ok(!j.erreursJeu().length, 'retour et rechargement : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
}
// la voix : un faux moteur de parole qui note ce qu'on lui fait dire
function fausseVoix(langue) {
  return 'window.__dit = []; window.__notes = 0;' +
    'window.SpeechSynthesisUtterance = function (t) { this.text = t; };' +
    'Object.defineProperty(window, "speechSynthesis", { value: { getVoices: function () { return ' + (langue ? '[{ lang: "' + langue + '", localService: true, name: "essai" }]' : '[]') + '; },' +
    ' speak: function (u) { window.__dit.push(u.text); }, cancel: function () {}, addEventListener: function () {} } });' +
    'var AC = window.AudioContext; if (AC) { var c = AC.prototype.createOscillator; AC.prototype.createOscillator = function () { window.__notes++; return c.call(this); }; }';
}
async function sceneVoix(nav, base) {
  // 1. une voix française : à 4 ans, tout ce qui est écrit est dit (consigne, aide, leçon)
  var j = await ouvrir(nav, base, { taille: [1180, 820], init: fausseVoix('fr-FR') }), page = j.page;
  await toucher(j, '.age[data-age="4"]'); await pause(page, 400);
  var n = await page.evaluate(function () { return window.Defis['4'].length; });
  for (var i = 0; i < n; i++) {
    var e = await etat(page), dit0 = await page.evaluate(function () { return window.__dit.slice(); });
    ok(dit0.length && dit0[dit0.length - 1].replace(/\s/g, ' ') === e.consigne.replace(/’/g, "'").replace(/\s/g, ' '), 'voix 4 ans défi ' + (i + 1) + ' : la consigne doit être dite (« ' + (dit0[dit0.length - 1] || '') + ' »)');
    if (i === 1) {                                         // une erreur : l'aide est dite aussi
      var r = await page.evaluate(mauvaisesPoses), x = r.poses[0];
      await poser(j, x.k, x.id, 'glisse'); await pause(page, 400);
      var e2 = await etat(page), dit1 = await page.evaluate(function () { return window.__dit.slice(); });
      ok(dit1[dit1.length - 1].replace(/\s/g, ' ') === e2.consigne.replace(/’/g, "'").replace(/\s/g, ' '), 'voix 4 ans : l’aide après une erreur doit être dite');
      await toucher(j, '#refaire'); await pause(page, 500);
    }
    await resoudre(j, 'glisse'); await attendreFini(page);
    var e3 = await etat(page), dit2 = await page.evaluate(function () { return window.__dit.slice(); });
    ok(dit2[dit2.length - 1].indexOf(e3.lecon.replace(/’/g, "'").replace(/\s/g, ' ').slice(0, 20)) >= 0 || dit2[dit2.length - 1].replace(/\s/g, ' ').indexOf(e3.lecon.replace(/’/g, "'").replace(/\s/g, ' ').slice(0, 20)) >= 0, 'voix 4 ans défi ' + (i + 1) + ' : la leçon doit être dite (« ' + dit2[dit2.length - 1] + ' »)');
    if (i === 0) {                                         // le bouton « écouter » redit
      var nb = dit2.length; await toucher(j, '#redire'); await pause(page, 100);
      ok(await page.evaluate(function () { return window.__dit.length; }) === nb + 1, 'voix 4 ans : le bouton « écouter » doit redire');
    }
    await suivant(j); await pause(page, 500);
  }
  ok(!j.erreursJeu().length, 'voix : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
  // 2. son coupé : ni voix ni notes, et le réglage est gardé
  j = await ouvrir(nav, base, { taille: [1180, 820], init: fausseVoix('fr-FR') }); page = j.page;
  await toucher(j, '#son');
  ok(await page.getAttribute('#son', 'aria-pressed') === 'true', 'son coupé : le bouton doit le montrer');
  await page.reload(); await pret(page);
  ok(await page.getAttribute('#son', 'aria-pressed') === 'true', 'son coupé : le réglage doit être gardé après rechargement');
  await toucher(j, '.age[data-age="4"]'); await pause(page, 500);
  await resoudre(j, 'glisse'); await attendreFini(page); await suivant(j); await pause(page, 500);
  var r2 = await page.evaluate(mauvaisesPoses); await poser(j, r2.poses[0].k, r2.poses[0].id, 'glisse'); await pause(page, 500);
  await toucher(j, '#redire'); await toucher(j, '#coup-de-pouce'); await pause(page, 500);
  var s = await page.evaluate(function () { return { dit: window.__dit.length, notes: window.__notes }; });
  ok(s.dit === 0 && s.notes === 0, 'son coupé : rien ne doit sonner ni parler (' + s.dit + ' phrases, ' + s.notes + ' notes)');
  await verifier(j, 'son coupé');
  await toucher(j, '#son'); await pause(page, 100);
  ok(await page.evaluate(function () { return window.__notes; }) > 0, 'son remis : un petit son doit le confirmer');
  await j.ctx.close();
  // 3. pas de voix du tout, pas de voix française, moteur de parole qui lève : le jeu se joue quand même jusqu'au bout
  var CAS = {
    'speechSynthesis absent': function () { Object.defineProperty(window, 'speechSynthesis', { value: undefined }); delete window.SpeechSynthesisUtterance; },
    'aucune voix française': null,
    'aucune voix': null,
    'la parole lève une exception': function () { Object.defineProperty(window, 'speechSynthesis', { value: { getVoices: function () { throw new Error('cassé'); }, speak: function () { throw new Error('cassé'); }, cancel: function () { throw new Error('cassé'); } } }); },
    'pas de son (AudioContext absent)': function () { Object.defineProperty(window, 'AudioContext', { value: undefined }); Object.defineProperty(window, 'webkitAudioContext', { value: undefined }); }
  };
  for (var nom of Object.keys(CAS)) {
    var init = CAS[nom] || (nom === 'aucune voix' ? fausseVoix('') : fausseVoix('en-US'));
    await parcours(nav, base, [1024, 768], '4', { nom: nom, init: init, court: nom === 'speechSynthesis absent' ? 0 : 3, sansMemoire: true, fin: async function (jj) {
      var d = await jj.page.evaluate(function () { return window.__dit ? window.__dit.length : 0; });
      ok(d === 0, nom + ' : on ne doit pas parler avec une voix qui n’est pas française (' + d + ')');
    } });
  }
}
async function scenePaquet(nav, base) {
  // sans paquet.js (404) : la fin s'affiche sans cadeau et sans erreur du jeu
  await parcours(nav, base, [1180, 820], '7', { nom: 'paquet.js absent', sansPaquet: true, facon: 'touche', fin: async function (j) {
    ok(await j.page.evaluate(function () { return document.getElementById('paquet').hidden && !window.Paquet; }), 'paquet.js absent : pas de cadeau annoncé');
  } });
  // avec paquet.js : un paquet de cartes le premier jour, pas deux
  var memo = { muet: true, fait: { '4': [1, 1, 1, 1, 1, 1, 1, 1, 1], '7': [] } };
  var j = await ouvrir(nav, base, { taille: [1180, 820], memo: memo }), page = j.page;
  for (var tour = 0; tour < 2; tour++) {
    await toucher(j, '.age[data-age="4"]'); await pause(page, 500);
    if (tour) { await toucher(j, '#etapes .etape:last-child'); await pause(page, 500); }
    await resoudre(j, 'glisse'); await attendreFini(page); await suivant(j);
    await attendre(page, function () { return document.body.dataset.ecran === 'final'; });
    var p = await page.evaluate(function () { var a = document.getElementById('paquet'), al = null; try { al = JSON.parse(localStorage.getItem('cartes-album-4')); } catch (e) { /* rien */ } return { vu: !a.hidden, href: a.getAttribute('href'), album: al }; });
    if (!tour) { ok(p.vu && /cartes\/index\.html\?age=4$/.test(p.href) && p.album && p.album.paquets === 1, 'paquet de cartes : annoncé et posé dans l’album à la première réussite ' + JSON.stringify(p)); await verifier(j, 'final avec paquet'); await capture(j, '4-final-paquet'); }
    else ok(!p.vu && p.album.paquets === 1, 'paquet de cartes : un seul par jour ' + JSON.stringify(p));
    await toucher(j, '#changer'); await pause(page, 500);
  }
  await j.ctx.close();
}
// mouvement réduit : tout se joue, plus rien ne clignote ni ne tombe
async function sceneCalme(nav, base) {
  for (var age of ['4', '7']) await parcours(nav, base, [1024, 768], age, { nom: 'mouvement réduit', calme: true, fin: async function (j) {
    var a = await j.page.evaluate(function () {
      return Array.prototype.filter.call(document.querySelectorAll('*'), function (e) { var s = getComputedStyle(e); return s.animationName !== 'none' && s.animationPlayState === 'running' && e.getBoundingClientRect().width > 0 && s.animationIterationCount === 'infinite'; })
        .map(function (e) { return (e.id || e.getAttribute('class') || e.tagName) + ':' + getComputedStyle(e).animationName; });
    });
    ok(!a.length, 'mouvement réduit : des animations sans fin tournent encore (' + a.slice(0, 5).join(', ') + ')');
  } });
}
// au repos, le jeu ne doit plus réveiller le navigateur : pas de boucle d'animation quand rien ne bouge, ni onglet caché
async function sceneRepos(nav, base) {
  var j = await ouvrir(nav, base, { taille: [1180, 820], memo: { muet: false, fait: { '4': [1, 1, 1, 1, 1, 1], '7': [1] } }, init: function () {
    window.__images = 0; var raf = window.requestAnimationFrame; window.requestAnimationFrame = function (f) { window.__images++; return raf.call(window, f); };
  } }), page = j.page;
  async function images(ms) { var a = await page.evaluate(function () { return window.__images; }); await pause(page, ms); return (await page.evaluate(function () { return window.__images; })) - a; }
  await pause(page, 600);
  var n = await images(1000);
  ok(n === 0, 'repos : sur l’accueil, le jeu demande ' + n + ' images par seconde au navigateur sans que rien ne le demande');
  await toucher(j, '.age[data-age="7"]'); await pause(page, 900);                 // 7 ans défi 2 : une question, la machine est à l'arrêt
  var e = await etat(page); n = await images(1000);
  ok(e.question && e.anime === false && n === 0, 'repos : machine à l’arrêt (question), la boucle d’animation doit s’arrêter (' + n + ' images/s, anime ' + e.anime + ')');
  await toucher(j, '#maison'); await pause(page, 400);
  await toucher(j, '.age[data-age="4"]'); await pause(page, 2500);                // 4 ans défi 7 : la balançoire, immobile une fois retombée
  e = await etat(page); n = await images(1000);
  ok(e.anime === false && n === 0, 'repos : balançoire immobile, la boucle d’animation doit s’arrêter (' + n + ' images/s)');
  await resoudre(j, 'glisse'); await pause(page, 300);
  ok((await etat(page)).anime === true, 'repos : la balançoire bouge, la boucle doit tourner');
  await attendreFini(page); await pause(page, 3500);                              // confettis tombés
  n = await images(1000);
  ok(n === 0, 'repos : après la fête, plus rien ne doit tourner (' + n + ' images/s)');
  // l'onglet passe derrière pendant qu'un doigt tient une pièce : elle rentre au tiroir, la voix se tait
  await suivant(j); await pause(page, 500);
  var a = await ouPiece(page, 0);
  await glisser(j, a, { x: a.x + 80, y: a.y - 200 }, { tient: true });
  await page.evaluate(function () { Object.defineProperty(document, 'hidden', { value: true, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); });
  await pause(page, 400);
  ok(await page.evaluate(function () { return !document.querySelector('#scene .piece.tenue'); }), 'onglet caché : la pièce tenue doit être lâchée');
  await touche(j, 'touchEnd', []);
  await page.evaluate(function () { Object.defineProperty(document, 'hidden', { value: false, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); });
  await pause(page, 300);
  await resoudre(j, 'glisse');
  try { await attendreFini(page); } catch (x) { ok(false, 'onglet caché puis revenu : le défi ne se réussit plus'); }
  ok(!j.erreursJeu().length, 'repos : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
}
// les variantes : d'une partie à l'autre, les défis ne sont pas toujours les mêmes
async function sceneVariete(nav, base) {
  var vues = { '4': {}, '7': {} }, N = 6;
  for (var tour = 0; tour < N; tour++) {
    var j = await ouvrir(nav, base, { taille: [1024, 768], memo: { muet: true, fait: { '4': [1, 1, 1, 1, 1, 1, 1, 1, 1, 1], '7': [1, 1, 1, 1, 1, 1, 1, 1, 1, 1] } } }), page = j.page;
    for (var age of ['4', '7']) {
      await toucher(j, '.age[data-age="' + age + '"]'); await pause(page, 200);
      var n = await page.evaluate(function (a) { return window.Defis[a].length; }, age);
      for (var i = 0; i < n; i++) {
        await toucher(j, '#etapes .etape:nth-child(' + (i + 1) + ')'); await pause(page, 120);
        var e = await etat(page);
        var sig = JSON.stringify([e.consigne, e.reponse, e.solution, e.pieces.map(function (p) { return [p.def, Math.round(p.x)]; }), e.trous.map(function (t) { return [t.id, Math.round(t.x), Math.round(t.y)]; }),
          await page.evaluate(function () { return Array.prototype.map.call(document.querySelectorAll('#scene .roue-fixe'), function (g) { return g.getAttribute('transform'); }); })]);
        (vues[age][i] = vues[age][i] || {})[sig] = 1;
      }
      await toucher(j, '#maison'); await pause(page, 150);
    }
    ok(!j.erreursJeu().length, 'variété : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
  ['4', '7'].forEach(function (age) {
    var fixes = Object.keys(vues[age]).filter(function (i) { return Object.keys(vues[age][i]).length < 2; }).map(function (i) { return +i + 1; });
    dit('  ' + age + ' ans : versions différentes vues en ' + N + ' parties, défi par défi : ' + Object.keys(vues[age]).map(function (i) { return Object.keys(vues[age][i]).length; }).join(' '));
    ok(fixes.length <= 1, 'variété ' + age + ' ans : défis toujours identiques d’une partie à l’autre : ' + fixes.join(', '));
  });
}

/* ───────── la fluidité (--perf) ───────── */
function sondes() {
  var S = window.__sondes = { images: [], longues: [], touchers: [], compte: 0 };
  S.lancer = function () { var moi = S.compte = (S.compte || 0) + 1; requestAnimationFrame(function tour(t) { if (S.compte !== moi) return; S.images.push(t); requestAnimationFrame(tour); }); };
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { S.longues.push(Math.round(e.duration)); }); }).observe({ type: 'longtask', buffered: true }); } catch (e) { /* pas de mesure */ }
  // le délai entre le doigt posé et l'image qui suit le travail du jeu (peinture comprise : on attend la tâche d'après)
  window.addEventListener('pointerdown', function (ev) { var t0 = ev.timeStamp; requestAnimationFrame(function () { setTimeout(function () { S.touchers.push(Math.round(performance.now() - t0)); }, 0); }); }, true);
}
function mediane(t) { var u = t.slice().sort(function (a, b) { return a - b; }); return u.length ? u[Math.floor(u.length / 2)] : 0; }
async function fluidite(nav, base, taux) {
  var j = await ouvrir(nav, base, { taille: [1180, 820], memo: { muet: false, fait: { '4': [1, 1, 1, 1, 1, 1, 1, 1, 1], '7': [] } }, init: sondes, sansAller: true });
  var page = j.page, cdp = j.cdp, r = {};
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: taux });
  await page.goto(base + JEU); await pret(page);
  // deux sessions : l'une compte le temps d'horloge, l'autre le temps de calcul réellement consommé par le fil principal
  // (insensible aux autres programmes de la machine, et au ralentissement simulé : à multiplier par le taux pour une tablette)
  var cdp2 = await j.ctx.newCDPSession(page);
  await cdp.send('Performance.enable'); await cdp2.send('Performance.enable', { timeDomain: 'threadTicks' });
  async function compteurs() {
    var m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(function (x) { m[x.name] = x.value; });
    (await cdp2.send('Performance.getMetrics')).metrics.forEach(function (x) { m['cpu' + x.name] = x.value; }); m.t = Date.now(); return m;
  }
  var c0;
  async function debut() { await page.evaluate(function () { var S = window.__sondes; S.images = []; S.longues = []; S.touchers = []; S.lancer(); }); c0 = await compteurs(); }
  async function fin(nom) {
    var c1 = await compteurs(), m = await page.evaluate(function () {
      var S = window.__sondes, t = S.images, d = [], i; S.compte += 1;
      for (i = 1; i < t.length; i++) d.push(t[i] - t[i - 1]);
      var duree = t.length > 1 ? t[t.length - 1] - t[0] : 0;
      return { ips: duree ? Math.round(d.length / duree * 10000) / 10 : 0, pire: d.length ? Math.round(Math.max.apply(null, d)) : 0, lentes: d.filter(function (x) { return x > 34; }).length, n: d.length,
        longues: S.longues.length, longueMax: S.longues.length ? Math.max.apply(null, S.longues) : 0, touchers: S.touchers.slice() };
    });
    var n = Math.max(1, m.n);
    m.script = Math.round((c1.ScriptDuration - c0.ScriptDuration) / n * 10000) / 10;                 // ms de script par image
    m.travail = Math.round((c1.TaskDuration - c0.TaskDuration) / n * 10000) / 10;                   // ms de fil principal par image (script, styles, mise en page, peinture)
    m.style = Math.round((c1.RecalcStyleDuration - c0.RecalcStyleDuration + c1.LayoutDuration - c0.LayoutDuration) / n * 10000) / 10;
    m.occupe = Math.round((c1.TaskDuration - c0.TaskDuration) / ((c1.t - c0.t) / 1000) * 100);
    m.calcul = Math.round((c1.cpuTaskDuration - c0.cpuTaskDuration) / ((c1.t - c0.t) / 1000) * 1000);       // ms de calcul du fil principal par seconde de jeu (hors ralenti)
    m.toucher = mediane(m.touchers);
    r[nom] = m;
  }
  // 1. l'accueil : 2,5 s sans toucher, puis le toucher sur « 4 ans »
  await pause(page, 1000); await debut(); await pause(page, 2500);
  await toucher(j, '.age[data-age="4"]'); await pause(page, 250); await fin('accueil');
  // 2. en jeu : le dernier défi des 4 ans (6 roues). Deux roues posées, la machine tourne ; puis un doigt promène la troisième.
  await pause(page, 500);
  var e = await etat(page), ids = Object.keys(e.solution);
  await debut();
  await poser(j, e.solution[ids[0]], ids[0], 'glisse'); await poser(j, e.solution[ids[1]], ids[1], 'touche');
  await pause(page, 2500); await fin('jeu');
  var a = await ouPiece(page, e.solution[ids[2]]), t = await ouTrou(page, ids[2]);
  await debut();
  await touche(j, 'touchStart', [a]);
  for (var i = 1; i <= 110; i++) { var f = i / 110, ang = f * Math.PI * 4; await touche(j, 'touchMove', [{ x: a.x + (t.x - a.x) * f + Math.sin(ang) * 120 * (1 - f), y: a.y + (t.y + 8 - a.y) * f + Math.cos(ang) * 60 * (1 - f) - 60 * (1 - f) }]); await pause(page, 16); }
  await fin('glisser');
  // 3. la fête : la roue lâchée, tout tourne, confettis, bandeau ; puis « Terminer » et l'écran final
  await debut();
  await touche(j, 'touchEnd', []);
  await attendreFini(page); await pause(page, 1800);
  await pause(page, 200); await toucher(j, '#suivant'); await pause(page, 500); await fin('fete');
  await debut(); await pause(page, 4500); await fin('final');
  ok(!j.erreursJeu().length, 'fluidité : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
  return r;
}
async function mesuresPerf(nav, base) {
  var TAUX = 4, PASSES = +option('passes') || 3, passes = [], med = {};
  dit('\nFluidité, processeur ralenti ' + TAUX + ' fois (1180x820, au doigt, ' + PASSES + ' passes, médiane)');
  for (var p = 0; p < PASSES; p++) passes.push(await fluidite(nav, base, TAUX));
  ['accueil', 'jeu', 'glisser', 'fete', 'final'].forEach(function (n) {
    var m = med[n] = {};
    ['ips', 'pire', 'lentes', 'n', 'longues', 'longueMax', 'script', 'travail', 'style', 'occupe', 'calcul', 'toucher'].forEach(function (c) { m[c] = mediane(passes.map(function (r) { return r[n][c]; })); });
    dit('  ' + (n + '        ').slice(0, 8) + String(m.ips).padStart(5) + ' images/s   script ' + String(m.script).padStart(5) + ' ms/image   fil principal ' + String(m.travail).padStart(5) + ' ms/image (' + String(m.occupe).padStart(3) + ' %)   calcul réel ' + String(m.calcul).padStart(4) + ' ms/s   pire image ' + String(m.pire).padStart(4) + ' ms   images > 34 ms : ' +
      String(m.lentes).padStart(3) + '/' + m.n + '   longues tâches : ' + m.longues + ' (max ' + m.longueMax + ' ms)' + (n === 'glisser' || n === 'final' ? '' : '   toucher → image : ' + m.toucher + ' ms'));
  });
  // garde-fous larges : la machine d'essai est partagée et n'est pas une tablette, on ne refuse que l'effondrement
  ok(med.jeu.ips >= 30 && med.glisser.ips >= 30, 'fluidité : moins de 30 images/s en jeu (' + med.jeu.ips + ' ; pendant un glisser ' + med.glisser.ips + ')');
  ok(med.jeu.toucher <= 200, 'fluidité : plus de 200 ms entre le toucher et l’image en jeu (' + med.jeu.toucher + ')');
  var sortie = [option('perf'), option('perf-seule')].filter(function (x) { return typeof x === 'string'; })[0];
  if (sortie) fs.writeFileSync(sortie, JSON.stringify({ mediane: med, passes: passes }, null, 1));
}

/* ───────── tout enchaîner ───────── */
(async function () {
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port + '/', nav = await chromium.launch(), t0 = Date.now();
  try {
    if (!SEUL) {
      // 0. la preuve par le calcul : chaque défi (et chacune de ses variantes) a une solution avec les pièces fournies
      var v = cp.spawnSync(process.execPath, [path.join(RACINE, JEU, 'verifier.js')], { encoding: 'utf8' });
      ok(v.status === 0, 'verifier.js : ' + String(v.stdout).split('\n').filter(function (l) { return /✗|problème/.test(l); }).join(' | ') + String(v.stderr).slice(0, 300));
      dit('verifier.js : ' + String(v.stdout).trim().split('\n').pop());
      if (!SCENE) {
        for (var t of TAILLES) for (var age of ['4', '7']) {
          dit('Parcours ' + nomTaille(t) + ', ' + age + ' ans');
          try { await parcours(nav, base, t, age); } catch (x) { ok(false, 'parcours ' + nomTaille(t) + ' ' + age + ' ans : ' + String(x.message).split('\n')[0]); }
        }
      }
      var SCENES = { erreurs: sceneErreurs, montages: sceneMontages, pouce: sceneCoupDePouce, double: sceneDoubleToucher, doigts: sceneDeuxDoigts, perdu: sceneDoigtPerdu, rotation: sceneRotation,
        sauvegardes: sceneSauvegardes, interdite: sceneMemoireInterdite, retour: sceneRetourRechargement, voix: sceneVoix, paquet: scenePaquet, calme: sceneCalme, repos: sceneRepos, variete: sceneVariete };
      for (var nom of Object.keys(SCENES)) {
        if (SCENE && (SCENE === true || nom.indexOf(SCENE) < 0)) continue;
        dit('Scène : ' + nom);
        try { await SCENES[nom](nav, base); } catch (x) { ok(false, 'scène ' + nom + ' : ' + String(x.message).split('\n')[0]); }
      }
    }
    if (PERF) await mesuresPerf(nav, base);
  } finally { await nav.close(); srv.close(); }
  if (notes.length) { dit('\nÀ savoir :'); notes.forEach(function (n) { dit('  · ' + n); }); }
  dit('\n' + faits + ' vérifications en ' + Math.round((Date.now() - t0) / 1000) + ' s — ' + (echecs.length ? echecs.length + ' ÉCHEC(S)' : 'tout passe'));
  if (echecs.length) { dit(echecs.map(function (e) { return ' ✗ ' + e; }).join('\n')); process.exit(1); }
})().catch(function (e) { console.error(e); process.exit(1); });
