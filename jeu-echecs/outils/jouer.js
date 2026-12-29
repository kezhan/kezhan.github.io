#!/usr/bin/env node
// node jeu-echecs/outils/jouer.js [--perf [fichier.json]] [--captures dossier] [--racine dossier] [--vite] [--scene mot]
// Joue vraiment au royaume des échecs dans Chromium (Playwright), par des touchers sur l'écran : tous les défis aux deux
// âges et aux 5 tailles d'écran, puis les bêtises d'un enfant (taper partout, double toucher, deux doigts, retour, rechargement),
// les pannes (sauvegarde abîmée, mémoire interdite, pas de voix, pas de paquet.js) et les règles de la vraie partie
// (mat, pat, roque, prise en passant, promotion). Vérifie : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors
// de l'écran, rien qui se chevauche, aucun texte coupé. Serveur statique intégré sur un port libre. Code de sortie 1 au moindre échec.
//   --perf      mesure aussi la fluidité, processeur ralenti 4 fois (3 mesures, médiane) : script par image, longues tâches, délai toucher → image
//   --perf-seule [fichier.json]   rien que les mesures de fluidité
//   --captures  enregistre une image de chaque écran dans le dossier donné
//   --racine    sert un autre dossier que le site (pour comparer avec une ancienne version)
//   --vite      une seule taille d'écran (1180x820)
//   --taille LxH  une seule taille d'écran, au choix (par exemple 844x390)
//   --sans-scenes  seulement les parcours complets
//   --sans-parcours  seulement les scènes
//   --scene mot seulement les scènes dont le nom contient ce mot (sans les parcours)
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(option('racine') || path.join(__dirname, '..', '..'));
var SCENE = option('scene'), CAPTURES = option('captures'), VITE = !!option('vite');
var SEUL = !!option('perf-seule'), PERF = !!option('perf') || SEUL;
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var AGE = +option('age') || 0;
var MIN = 44, CLE = 'echecs-royaume';

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function dit(s) { console.log(s); }
function ou(e) { var l = String(e.stack || '').split('\n').filter(function (x) { return /jouer\.js/.test(x); }).map(function (x) { return (x.match(/jouer\.js:(\d+)/) || [])[1]; }); return l.length ? ' (lignes ' + l.slice(0, 3).join(', ') + ')' : ''; }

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
// o : { taille, calme, tactile (vrai par défaut), sansPaquet, init (fonction lancée avant le jeu), memo (sauvegarde à poser), sansAller }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || TAILLES[0], tactile = o.tactile !== false;
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: 1, hasTouch: tactile, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error') erreurs.push('console.error : ' + m.text()); });
  // les polices viennent d'un autre site : on ne dépend pas du réseau pour l'essai
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });
  if (o.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.fulfill({ status: 404, contentType: 'text/plain', body: 'absent' }); });
  if (o.init) await page.addInitScript(o.init, o.initArg);
  if (o.memo !== undefined) await page.addInitScript(function (a) { if (!sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', '1'); localStorage.setItem(a.cle, a.m); } }, { cle: CLE, m: typeof o.memo === 'string' ? o.memo : JSON.stringify(o.memo) });
  var j = { ctx: ctx, page: page, erreurs: erreurs, tactile: tactile, calme: !!o.calme, base: base,
    erreursJeu: function () { return erreurs.filter(function (e) { return !(o.sansPaquet && /Failed to load resource/.test(e)); }); } };
  if (!o.sansAller) await aller(j);
  return j;
}
async function aller(j) {
  await j.page.goto(j.base + 'jeu-echecs/');
  await j.page.waitForFunction(function () { return window.RoyaumeEchecs && document.body.dataset.ecran; });
}
function pause(page, ms) { return page.waitForTimeout(ms); }
async function toucherXY(j, x, y) { if (j.tactile) await j.page.touchscreen.tap(x, y); else await j.page.mouse.click(x, y); }
async function toucher(j, sel) {
  var b = await j.page.locator(sel).first().boundingBox();
  if (!b) throw new Error('introuvable : ' + sel);
  await toucherXY(j, b.x + b.width / 2, b.y + b.height / 2);
}
// la pièce se cherche par son nom français, lu dans la page : le robot joue aussi en anglais
async function choisirPromo(j, nom) { var k = nom ? await j.page.evaluate(function (n) { return Array.prototype.findIndex.call(document.querySelectorAll('#promoChoix button'), function (b) { return b.getAttribute('aria-label') === n; }); }, nom) : 0; await toucher(j, '#promoChoix button >> nth=' + k); }
function ecran(page) { return page.evaluate(function () { return document.body.dataset.ecran; }); }
function memoLu(page) { return page.evaluate(function (c) { try { return JSON.parse(localStorage.getItem(c)); } catch (e) { return null; } }, CLE); }
function tousFaits(n) { var f = {}; for (var i = 0; i < n; i++) f[i] = 1; return f; }

/* ───────── où en est-on, et quel est le bon geste ? (on lit l'état, on ne joue jamais par les fonctions du jeu) ───────── */
function situation(page, o) {
  return page.evaluate(function (o) {
    var R = window.RoyaumeEchecs, J = R.etat(), E = window.Echecs, D = window.Defis, r = { ecran: document.body.dataset.ecran };
    r.bravo = !document.getElementById('voile').hidden; r.promo = !document.getElementById('promo').hidden;
    if (!J) return r;
    var d = J.defi; r.i = J.i; r.type = d.type; r.manche = J.manche; r.bloque = !!J.bloque; r.fini = !!J.fini; r.sel = J.sel; r.erreurs = J.erreurs;
    r.n = J.s ? J.s.w : 0; r.tour = J.s ? J.s.tour : '';
    if (r.bravo || r.promo || r.bloque || r.fini) return r;
    var m = J.m || (d.manches && d.manches[J.manche]);
    if (d.type === 'trouve') {
      r.carte = m.cible; r.fausse = m.choix.filter(function (c) { return c !== m.cible; })[0];
    } else if (d.type === 'danger') {
      r.cases = J.cibles.filter(function (i) { return J.trouves.indexOf(i) < 0; });
      r.sures = []; J.s.sq.forEach(function (p, i) { if (p && p.c === 'w' && J.cibles.indexOf(i) < 0) r.sures.push(i); });
    } else if (d.type === 'solo') {
      var sol = D.resoudre(d, J.s, J.reste, 400000), max = J.max || d.max;
      if (!sol || (max && J.coups + sol.length > max)) r.recommencer = true; else r.coup = { de: sol[0].de, a: sol[0].a };
    } else if (d.type === 'finale') {
      if (J.s.tour === 'w') { var z = window.Tactique.chasser(J.s, J.rep); r.coup = { de: z.de, a: z.a }; }
    } else if (d.type === 'partie') {
      if (J.s.tour === 'w') { var c = E.choisir(J.s, o && o.faible ? 1 : 3, function () { return 0; }); r.coup = { de: c.de, a: c.a, promo: c.promo }; }
    } else {
      var tous = E.coups(J.s), T = window.Tactique, genre = d.type === 'mat2' && m.temps ? 'mat' : d.type, bons = tous.filter(function (c) { return D.juger(genre, J.s, c, m).ok; });
      r.coup = { de: bons[0].de, a: bons[0].a };
      var faux = tous.filter(function (c) { return !D.juger(genre, J.s, c, m).ok; })[0]; r.cle = d.type + J.manche + (m.temps || 0);
      if (faux) r.faux = { de: faux.de, a: faux.a };
    }
    // un coup interdit, pour voir l'aide : une case où la pièce choisie ne peut pas aller
    if (J.s && r.coup) {
      var permis = {}; E.coups(J.s, r.coup.de).forEach(function (c) { permis[c.a] = 1; });
      for (var k = 0; k < J.s.sq.length; k++) if (!permis[k] && k !== r.coup.de && !J.s.sq[k]) { r.interdit = { de: r.coup.de, a: k }; break; }
    }
    return r;
  }, { faible: !!(o && o.faible) });
}
async function centreCase(page, i) {
  return page.evaluate(function (i) {
    var J = window.RoyaumeEchecs.etat(), n = J.s.w, b = document.getElementById('plateau').getBoundingClientRect();
    return { x: b.left + (i % n + 0.5) * b.width / n, y: b.top + (Math.floor(i / n) + 0.5) * b.height / n, c: b.width / n };
  }, i);
}
async function toucherCase(j, i) { var c = await centreCase(j.page, i); await toucherXY(j, c.x, c.y); }
async function jouerCoup(j, coup, sel) {
  if (sel !== coup.de) await toucherCase(j, coup.de);
  await toucherCase(j, coup.a);
}
async function glisserCoup(j, coup) {     // le doigt glisse la pièce (essayé à la souris : mêmes événements « pointer »)
  var a = await centreCase(j.page, coup.de), b = await centreCase(j.page, coup.a), m = j.page.mouse;
  await m.move(a.x, a.y); await m.down();
  for (var k = 1; k <= 6; k++) await m.move(a.x + (b.x - a.x) * k / 6, a.y + (b.y - a.y) * k / 6);
  await m.up();
}
function attendreLibre(page, ms) {      // le jeu attend un geste (ou montre un carton)
  return page.waitForFunction(function () {
    var J = window.RoyaumeEchecs.etat();
    if (!J) return true;
    if (!document.getElementById('voile').hidden || !document.getElementById('promo').hidden) return true;
    return !J.bloque && !J.fini && (!J.s || J.defi.type !== 'partie' && J.defi.type !== 'finale' || J.s.tour === 'w');
  }, null, { timeout: ms || 15000 });
}
// joue le défi ouvert jusqu'au carton « bravo ». chaque(x, quand) : pour mesurer et photographier. o.erreur : une erreur exprès par manche.
async function jouerDefi(j, o) {
  o = o || {};
  var page = j.page, tours = 0, vu = {};
  await pause(page, 400);      // juste après un changement d'écran, le jeu ignore les touchers (double toucher)
  for (;;) {
    if (++tours > 900) throw new Error('défi sans fin');
    await attendreLibre(page);
    var x = await situation(page, o);
    if (x.bravo) return x;
    if (x.ecran !== 'jeu') throw new Error('on a quitté le jeu (' + x.ecran + ')');
    if (x.promo) { await choisirPromo(j, o.promo); await pause(page, 60); continue; }
    if (x.bloque || x.fini) { await pause(page, 60); continue; }
    var cle = x.type + ':' + x.manche;
    if (o.erreur && x.faux && /^(tactique|special|mat2)/.test(x.cle) && !vu['f' + x.cle]) { vu['f' + x.cle] = 1; await jouerCoup(j, x.faux, x.sel); await pause(page, 300); if (o.chaque) await o.chaque(x, 'aide'); await pause(page, 3900); continue; }
    if (o.chaque && !vu[cle]) { vu[cle] = 1; await o.chaque(x, 'debut'); }
    if (o.erreur && !vu['e' + cle]) {
      vu['e' + cle] = 1;
      if (x.type === 'trouve') { await toucher(j, '#cartes button[data-t="' + x.fausse + '"]'); await pause(page, 250); if (o.chaque) await o.chaque(x, 'aide'); await pause(page, 1500); continue; }
      if (x.type === 'danger' && x.sures.length) { await toucherCase(j, x.sures[0]); await pause(page, 250); if (o.chaque) await o.chaque(x, 'aide'); await pause(page, 1900); continue; }
      if (x.interdit) { await jouerCoup(j, x.interdit, x.sel); await pause(page, 250); if (o.chaque) await o.chaque(x, 'aide'); await pause(page, 1300); continue; }
    }
    if (x.type === 'trouve') { await toucher(j, '#cartes button[data-t="' + x.carte + '"]'); await pause(page, 80); continue; }
    if (x.type === 'danger') { await toucherCase(j, x.cases[0]); await pause(page, 80); continue; }
    if (x.recommencer) { await toucher(j, '#recommencer'); await pause(page, 80); continue; }
    if (!x.coup) { await pause(page, 60); continue; }
    if (o.glisser) await glisserCoup(j, x.coup); else await jouerCoup(j, x.coup, x.sel);
    await pause(page, 40);
  }
}

/* ───────── mesurer la mise en page ───────── */
function mesurer(page) {
  return page.evaluate(function (MIN) {
    var L = document.documentElement.clientWidth, H = document.documentElement.clientHeight, pb = [];
    function nom(el) { return el.tagName.toLowerCase() + (el.id ? '#' + el.id : '') + (el.getAttribute('class') ? '.' + String(el.getAttribute('class')).trim().split(/\s+/).join('.') : '') + (el.dataset && el.dataset.t ? '[' + el.dataset.t + ']' : ''); }
    function visible(el) {
      if (el.closest('[hidden]')) return false;
      var st = getComputedStyle(el); if (st.visibility === 'hidden' || st.display === 'none') return false;
      var b = el.getBoundingClientRect(); return b.width > 0 && b.height > 0;
    }
    function tous(sel) { return Array.prototype.slice.call(document.querySelectorAll(sel)).filter(visible); }
    function hors(b) { return b.left < -1 || b.top < -1 || b.right > L + 1 || b.bottom > H + 1; }
    function boite(b) { return '[' + [b.left, b.top, b.right, b.bottom].map(Math.round) + ']'; }
    if (document.documentElement.scrollWidth > L + 1) pb.push('la page déborde en largeur (' + document.documentElement.scrollWidth + ' > ' + L + ')');
    if (document.documentElement.scrollHeight > H + 1) pb.push('la page déborde en hauteur (' + document.documentElement.scrollHeight + ' > ' + H + ')');
    var carton = !document.getElementById('voile').hidden || !document.getElementById('promo').hidden;
    // les cibles : tout ce qu'on peut toucher
    var cibles = tous(carton ? '.voile button, .voile a' : '#barre a, #barre button, main button, main a').filter(function (el) { return !el.disabled; });
    cibles.forEach(function (el) {
      var b = el.getBoundingClientRect();
      if (b.width < MIN - 0.5 || b.height < MIN - 0.5) pb.push('cible trop petite : ' + nom(el) + ' ' + Math.round(b.width) + '×' + Math.round(b.height));
      if (hors(b)) pb.push('hors écran : ' + nom(el) + ' ' + boite(b));
    });
    // deux cibles ne se recouvrent pas
    for (var a = 0; a < cibles.length; a++) for (var c = a + 1; c < cibles.length; c++) {
      var p = cibles[a].getBoundingClientRect(), q = cibles[c].getBoundingClientRect();
      if (Math.min(p.right, q.right) - Math.max(p.left, q.left) > 2 && Math.min(p.bottom, q.bottom) - Math.max(p.top, q.top) > 2) pb.push('se recouvrent : ' + nom(cibles[a]) + ' et ' + nom(cibles[c]));
    }
    // les cases du plateau sont des cibles elles aussi
    var J = window.RoyaumeEchecs.etat(), pl = document.getElementById('plateau');
    if (!carton && J && J.s && visible(pl)) {
      var cote = pl.getBoundingClientRect().width / J.s.w;
      if (cote < MIN - 0.5) pb.push('cases du plateau trop petites : ' + Math.round(cote * 10) / 10 + ' px (plateau ' + J.s.w + '×' + J.s.w + ')');
    }
    // les blocs : dans l'écran, et sans se marcher dessus
    var blocs = tous('#scene, #guide, #compteurs, #niveaux, #actions, #barre > *, .panneau, .carton');
    blocs.forEach(function (el) { var b = el.getBoundingClientRect(); if (hors(b)) pb.push('hors écran : ' + nom(el) + ' ' + boite(b)); });
    var zone = carton ? [] : tous('#scene, #bulle, #compteurs, #niveaux, #actions, #barre > *, .panneau');
    for (a = 0; a < zone.length; a++) for (c = a + 1; c < zone.length; c++) {
      p = zone[a].getBoundingClientRect(); q = zone[c].getBoundingClientRect();
      if (Math.min(p.right, q.right) - Math.max(p.left, q.left) > 2 && Math.min(p.bottom, q.bottom) - Math.max(p.top, q.top) > 2) pb.push('se chevauchent : ' + nom(zone[a]) + ' et ' + nom(zone[c]));
    }
    // un panneau qui défile cache une partie de son contenu
    tous('.panneau, .carton, #bulle').forEach(function (el) { if (el.scrollHeight > el.clientHeight + 2) pb.push('contenu coupé (il faut faire défiler) : ' + nom(el) + ' ' + el.scrollHeight + ' > ' + el.clientHeight); });
    // le texte coupé
    tous('button:not(.pas), #num, #retour, h1, h2, h3, #bulle b, #bulle span, #compteurs .jauge, .carton p, .histoire, #paquet').forEach(function (el) {
      var marge = parseFloat(getComputedStyle(el).fontSize) * 0.4;
      if (el.scrollWidth > el.clientWidth + 1 && getComputedStyle(el).display !== 'inline') pb.push('texte coupé : ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' »');
      else if (el.scrollHeight > el.clientHeight + marge && getComputedStyle(el).display !== 'inline') pb.push('texte coupé en hauteur : ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' »');
    });
    // un texte dans un bouton ne dépasse pas du bouton
    tous('button .mot, button b, button > span, #paquet > span').forEach(function (el) {
      var b = el.getBoundingClientRect(), p2 = el.closest('button, a').getBoundingClientRect();
      if (b.left < p2.left - 1 || b.right > p2.right + 1 || b.top < p2.top - 1 || b.bottom > p2.bottom + 1) pb.push('dépasse de son bouton : ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' »');
    });
    // typographie : pas d'espace ordinaire avant ! ? : ; » ni après «, pas d'apostrophe droite
    tous('#bulle, .carton, .panneau, #compteurs, #num').forEach(function (el) {
      var t = el.innerText || '';
      if (!(window.Langues && Langues.active) && / [!?:;»]|« |'/.test(t)) pb.push('typographie : « ' + t.replace(/\s+/g, function (s) { return s.indexOf('\u00a0') >= 0 || s.indexOf('\u202f') >= 0 ? '⍽' : ' '; }).slice(0, 80) + ' »');
    });
    return pb;
  }, MIN);
}
var nCapture = 0;
async function photo(page, nom) {
  if (!CAPTURES) return;
  fs.mkdirSync(CAPTURES, { recursive: true });
  await page.screenshot({ path: path.join(CAPTURES, nom.replace(/[^\w.-]+/g, '_') + '.png') });
  nCapture++;
}
async function controler(j, ou) {
  var pb = await mesurer(j.page);
  ok(!pb.length, ou + ' : ' + pb.join(' ; '));
  await photo(j.page, ou);
}

/* ───────── 1. tous les défis, aux deux âges, à chaque taille ───────── */
async function parcours(nav, base, taille, o) {
  var nomT = taille[0] + 'x' + taille[1], j = await ouvrir(nav, base, { taille: taille, calme: o.calme, tactile: o.tactile });
  var page = j.page;
  await pause(page, 600);
  await controler(j, nomT + ' accueil');
  for (var a = 0; a < 3; a++) {
    var age = [4, 7, 9][a]; if (AGE && AGE !== age) continue;
    if (AGE === 9) await page.evaluate(function () { var m = { son: true, fait: { 4: {}, 7: {}, 9: {} }, etapes: {}, niveau: 1 }; window.Defis[7].forEach(function (_, i) { m.fait[7][i] = 1; }); window.RoyaumeEchecs.memo().fait[7] = m.fait[7]; });
    await toucher(j, '.age[data-age="' + Math.min(age, 7) + '"]');
    if (age === 9) { await pause(page, 500); await toucher(j, '#plusDifficile'); await page.waitForFunction(function () { return document.body.dataset.age === '9'; }); }
    await page.waitForFunction(function () { return document.body.dataset.ecran === 'carte'; });
    await pause(page, 600);
    await controler(j, nomT + ' ' + age + 'ans carte vide');
    var n = await page.evaluate(function (a) { return window.Defis[a].length; }, age);
    await toucher(j, '.pas[data-defi="0"]');
    for (var i = 0; i < n; i++) {
      var etiq = nomT + ' ' + age + 'ans d' + (i + 1);
      await page.waitForFunction(function (i) { var J = window.RoyaumeEchecs.etat(); return J && J.i === i && document.getElementById('voile').hidden; }, i);
      var x = await jouerDefi(j, { erreur: true, glisser: o.glisser && i % 2 === 1, chaque: async function (x, quand) {
        await pause(page, quand === 'aide' ? 350 : 450);
        await controler(j, etiq + ' ' + x.type + (x.manche ? ' m' + (x.manche + 1) : '') + (quand === 'aide' ? ' aide' : ''));
        if (x.type === 'partie' && quand === 'debut') {      // l'indice et « reprendre » tiennent à l'écran aussi
          await toucher(j, '#indice'); await pause(page, 500); await controler(j, etiq + ' partie indice');
        }
      } });
      ok(x.bravo, etiq + ' : le carton de réussite arrive');
      await pause(page, 700);
      await controler(j, etiq + ' bravo');
      var m = await memoLu(page);
      ok(m && m.fait[age][i] === 1, etiq + ' : le défi est noté réussi');
      if (i < n - 1) await toucher(j, '#suivant'); else await toucher(j, '#versCarte');
    }
    await page.waitForFunction(function () { return document.body.dataset.ecran === 'carte'; });
    await pause(page, 600);
    await controler(j, nomT + ' ' + age + 'ans carte pleine');
    var etapes = await page.evaluate(function (a) { return window.Defis.etapes[a].length; }, age);
    var alb = await page.evaluate(function (a) { return JSON.parse(localStorage.getItem('cartes-album-' + Math.min(a, 7)) || '{}'); }, age);
    if (age === 9 && !AGE) etapes += await page.evaluate(function () { return window.Defis.etapes[7].length; });
    ok(alb.paquets === etapes, nomT + ' ' + age + ' ans : un paquet de cartes par étape dans l’album (' + alb.paquets + ' / ' + etapes + ')');
    ok(await page.locator('.pas.fait').count() === n, nomT + ' ' + age + ' ans : tous les défis sont cochés sur le chemin');
    await toucher(j, '#changer');
    await page.waitForFunction(function () { return document.body.dataset.ecran === 'accueil'; });
    await pause(page, 400);
  }
  ok(!j.erreursJeu().length, nomT + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
}

/* ───────── 2. les scènes : bêtises, pannes, règles ───────── */
async function ouvrirDefi(j, age, i) {      // par l'écran : l'âge, puis le rond du défi
  var page = j.page;
  if (await page.evaluate(function () { return !document.getElementById('voile').hidden; })) {      // un carton est affiché : on passe par son bouton
    await pause(page, 400); await toucher(j, '#versCarte'); await page.waitForFunction(function () { return document.body.dataset.ecran === 'carte'; });
  }
  if (await ecran(page) === 'jeu') { await toucher(j, '#maison'); await page.waitForFunction(function () { return document.body.dataset.ecran === 'carte'; }); }
  if (await ecran(page) === 'carte' && await page.evaluate(function () { return document.body.dataset.age; }) !== String(age)) { await pause(page, 400); await toucher(j, '#changer'); await page.waitForFunction(function () { return document.body.dataset.ecran === 'accueil'; }); }
  if (await ecran(page) === 'accueil') { await pause(page, 400); await toucher(j, '.age[data-age="' + age + '"]'); }
  await page.waitForFunction(function () { return document.body.dataset.ecran === 'carte'; });
  await pause(page, 400);      // juste après un changement d'écran, le jeu ignore les touchers (double toucher)
  await toucher(j, '.pas[data-defi="' + i + '"]');
  await page.waitForFunction(function (i) { var J = window.RoyaumeEchecs.etat(); return J && J.i === i; }, i);
  await pause(page, 400);
}
var TOUT = { son: true, fait: { 4: tousFaits(12), 7: tousFaits(17), 9: tousFaits(15) }, etapes: {}, niveau: 1 };
function graine(g) { return function () { g = (g * 1103515245 + 12345) & 0x7fffffff; return g / 0x7fffffff; }; }

var SCENES = [];
function scene(nom, f) { SCENES.push({ nom: nom, f: f }); }

// un enfant qui tape partout, vite : le défi ne doit pas se gagner tout seul
[[4, 0, 'qui est qui'], [4, 1, 'la tour'], [4, 5, 'le fou'], [4, 8, 'le roi'], [4, 11, 'tous ensemble'], [7, 0, 'tour et fou'], [7, 4, 'le pion'], [7, 7, 'protégée ou pas'],
  [7, 8, 'en danger'], [7, 9, 'échec au roi'], [7, 10, 'sauve ton roi'], [7, 11, 'mat']].forEach(function (c) {
  scene('taper partout ' + c[0] + ' ans défi ' + (c[1] + 1) + ' (' + c[2] + ')', async function (nav, base) {
    var gagne = 0, essais = 3;
    for (var e = 0; e < essais; e++) {
      var j = await ouvrir(nav, base, { memo: TOUT }), page = j.page, alea = graine(1000 + e * 77 + c[0] * 13 + c[1]);
      await ouvrirDefi(j, c[0], c[1]);
      var b = await page.locator('#scene').boundingBox();
      for (var k = 0; k < 60; k++) {
        if (await page.evaluate(function () { return !document.getElementById('voile').hidden; })) { gagne++; break; }
        if (await page.evaluate(function () { return !document.getElementById('promo').hidden; })) { await toucher(j, '#promoChoix button'); continue; }
        await toucherXY(j, b.x + alea() * b.width, b.y + alea() * b.height);
        await pause(page, 120);
      }
      if (k === 60) { await pause(page, 3000); if (await page.evaluate(function () { return !document.getElementById('voile').hidden; })) gagne++; }
      ok(!j.erreursJeu().length, 'taper partout : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
      await j.ctx.close();
    }
    ok(gagne === 0, 'taper partout (60 touchers au hasard sur le plateau, 3 essais) gagne le défi ' + (c[1] + 1) + ' des ' + c[0] + ' ans : ' + gagne + ' fois sur ' + essais);
  });
});

scene('double toucher', async function (nav, base) {
  var j = await ouvrir(nav, base, {}), page = j.page, b;
  // deux touchers très rapprochés sur l'âge : on arrive sur le chemin, pas dans un défi
  b = await page.locator('.age[data-age="4"]').boundingBox();
  await toucherXY(j, b.x + b.width / 2, b.y + b.height / 2); await toucherXY(j, b.x + b.width / 2, b.y + b.height / 2);
  await pause(page, 300);
  ok(await ecran(page) === 'carte', 'double toucher sur « 4 ans » : on est sur le chemin (' + await ecran(page) + ')');
  if (await ecran(page) !== 'carte') { await j.ctx.close(); return; }
  b = await page.locator('.pas[data-defi="0"]').boundingBox();
  await toucherXY(j, b.x + b.width / 2, b.y + b.height / 2); await toucherXY(j, b.x + b.width / 2, b.y + b.height / 2);
  await pause(page, 300);
  var x = await situation(page);
  ok(x.ecran === 'jeu' && x.i === 0 && x.manche === 0 && !x.erreurs, 'double toucher sur le défi 1 : le défi s’ouvre, sans réponse donnée par mégarde (manche ' + x.manche + ', erreurs ' + x.erreurs + ')');
  // double toucher sur la bonne carte : une seule manche avance
  x = await situation(page);
  b = await page.locator('#cartes button[data-t="' + x.carte + '"]').boundingBox();
  await toucherXY(j, b.x + b.width / 2, b.y + b.height / 2); await toucherXY(j, b.x + b.width / 2, b.y + b.height / 2);
  await attendreLibre(page); x = await situation(page);
  ok(x.manche === 1 && !x.erreurs, 'double toucher sur la bonne carte : on passe à la manche 2 seulement (manche ' + (x.manche + 1) + ', erreurs ' + x.erreurs + ')');
  await jouerDefi(j);
  await pause(page, 500);
  b = await page.locator('#suivant').boundingBox();
  await toucherXY(j, b.x + b.width / 2, b.y + b.height / 2); await toucherXY(j, b.x + b.width / 2, b.y + b.height / 2);
  await pause(page, 500); x = await situation(page);
  ok(x.ecran === 'jeu' && x.i === 1, 'double toucher sur « Suivant » : on est au défi 2 (défi ' + (x.i + 1) + ')');
  ok(x.type === 'solo' && !(await page.evaluate(function () { return window.RoyaumeEchecs.etat().coups; })), 'double toucher sur « Suivant » : aucun coup joué par mégarde');
  // double toucher sur la case d'arrivée : un seul coup
  x = await situation(page);
  var c = await centreCase(page, x.coup.a);
  await toucherXY(j, c.x, c.y); await toucherXY(j, c.x, c.y);
  await pause(page, 500);
  var e = await page.evaluate(function () { var J = window.RoyaumeEchecs.etat(); return { coups: J.coups, erreurs: J.erreurs }; });
  ok(e.coups === 1 && e.erreurs === 0, 'double toucher sur la case d’arrivée : un seul coup, pas d’erreur comptée (coups ' + e.coups + ', erreurs ' + e.erreurs + ')');
  ok(!j.erreursJeu().length, 'double toucher : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('deux doigts', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: TOUT }), page = j.page, cdp = await j.ctx.newCDPSession(page);
  await ouvrirDefi(j, 4, 11);      // la tour, le fou et le roi ensemble
  var x = await situation(page), a = await centreCase(page, x.coup.de), b = await centreCase(page, x.coup.a);
  var autre = await centreCase(page, 0);
  function pt(p, id) { return { x: Math.round(p.x), y: Math.round(p.y), id: id, radiusX: 8, radiusY: 8, force: 1 }; }
  // deux doigts posés en même temps, levés en même temps
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pt(a, 1), pt(autre, 2)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await pause(page, 200);
  // un doigt porte la pièce, un autre tape ailleurs, puis « Recommencer » pendant que la pièce est en l'air
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pt(a, 1)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [pt({ x: (a.x + b.x) / 2, y: (a.y + b.y) / 2 }, 1)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pt({ x: (a.x + b.x) / 2, y: (a.y + b.y) / 2 }, 1), pt(autre, 2)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [pt({ x: (a.x + b.x) / 2, y: (a.y + b.y) / 2 }, 1)] });
  var r = await page.locator('#recommencer').boundingBox();
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pt({ x: (a.x + b.x) / 2, y: (a.y + b.y) / 2 }, 1), pt({ x: r.x + r.width / 2, y: r.y + r.height / 2 }, 3)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [pt({ x: (a.x + b.x) / 2, y: (a.y + b.y) / 2 }, 1)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [pt(b, 1)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await pause(page, 300);
  // un geste interrompu par le système (touchCancel) ne doit pas geler le plateau
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pt(a, 1)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [pt(b, 1)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchCancel', touchPoints: [] });
  await pause(page, 300);
  ok(await page.locator('.piece.porte').count() === 0, 'deux doigts : aucune pièce ne reste en l’air');
  var fin = await jouerDefi(j);
  ok(fin.bravo, 'deux doigts : le défi se joue encore jusqu’au bout');
  ok(!j.erreursJeu().length, 'deux doigts : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

// sauvegardes abîmées : le jeu s'ouvre, se joue, et note la réussite
[['JSON invalide', '{"son":tru'], ['null', 'null'], ['un nombre', '42'], ['une liste', '[1,2,3]'], ['fait absurde', { son: 'non', fait: { 4: 'x', 7: 12 }, etapes: 5, niveau: 'fort' }],
  ['fait en liste', { son: 1, fait: { 4: [1, 1], 7: null }, etapes: [], niveau: -3 }], ['niveau 99', { son: true, fait: { 4: { 0: 1, 99: 1, '-1': 1 }, 7: {} }, etapes: { '4-0': 'oui' }, niveau: 99 }],
  ['ancienne version', { son: false, fait: { 4: { 0: 1 }, 7: {} } }]].forEach(function (c) {
  scene('sauvegarde abîmée : ' + c[0], async function (nav, base) {
    var j = await ouvrir(nav, base, { memo: c[1] }), page = j.page;
    await ouvrirDefi(j, 4, 0);
    var x = await jouerDefi(j); await pause(page, 300);
    var m = await memoLu(page);
    ok(x.bravo && m && m.fait && m.fait[4] && m.fait[4][0] === 1, 'sauvegarde abîmée (' + c[0] + ') : le défi 1 se joue et se note');
    ok(m && typeof m.son === 'boolean' && [1, 2, 3, 4].indexOf(m.niveau) >= 0 && m.etapes && typeof m.etapes === 'object' && !Array.isArray(m.fait[4]) && m.fait[7] && typeof m.fait[7] === 'object',
      'sauvegarde abîmée (' + c[0] + ') : la sauvegarde est remise d’aplomb : ' + JSON.stringify(m).slice(0, 120));
    await toucher(j, '#versCarte'); await pause(page, 200);
    await ouvrirDefi(j, 7, 0);
    x = await jouerDefi(j);
    ok(x.bravo, 'sauvegarde abîmée (' + c[0] + ') : le défi 1 des 7 ans se joue');
    ok(!j.erreursJeu().length, 'sauvegarde abîmée (' + c[0] + ') : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  });
});

[['getItem et setItem lèvent une exception', function () { Storage.prototype.getItem = function () { throw new Error('interdit'); }; Storage.prototype.setItem = function () { throw new Error('plein'); }; }],
  ['localStorage lui-même lève une exception', function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('SecurityError'); } }); }]].forEach(function (c) {
  scene('mémoire interdite : ' + c[0], async function (nav, base) {
    var j = await ouvrir(nav, base, { init: c[1] }), page = j.page;
    await ouvrirDefi(j, 4, 0);
    for (var i = 0; i < 4; i++) {      // toute l'étape 1 : la réussite et le paquet de cartes ne doivent rien casser
      var x = await jouerDefi(j); ok(x.bravo, 'mémoire interdite : défi ' + (i + 1) + ' réussi'); await pause(page, 300);
      if (i < 3) { await toucher(j, '#suivant'); await page.waitForFunction(function (i) { var J = window.RoyaumeEchecs.etat(); return J && J.i === i && document.getElementById('voile').hidden; }, i + 1); }
    }
    ok(await page.locator('#paquet').isHidden(), 'mémoire interdite : pas de paquet de cartes annoncé (il ne pourrait pas être gardé)');
    await toucher(j, '#versCarte'); await pause(page, 300);
    ok(await page.locator('.pas.fait').count() === 4, 'mémoire interdite : la progression tient le temps de la visite');
    ok(!j.erreursJeu().length, 'mémoire interdite (' + c[0] + ') : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  });
});

scene('paquet de cartes', async function (nav, base) {
  for (var sans = 0; sans < 2; sans++) {
    var j = await ouvrir(nav, base, { sansPaquet: !!sans }), page = j.page, quoi = sans ? 'paquet.js absent (404)' : 'paquet.js présent';
    await ouvrirDefi(j, 4, 0);
    for (var i = 0; i < 4; i++) {
      await jouerDefi(j); await pause(page, 400);
      if (i < 3) { ok(await page.locator('#paquet').isHidden(), quoi + ' : pas de paquet avant la fin de l’étape'); await toucher(j, '#suivant'); await page.waitForFunction(function (i) { var J = window.RoyaumeEchecs.etat(); return J && J.i === i && document.getElementById('voile').hidden; }, i + 1); }
    }
    var href = await page.locator('#paquet').getAttribute('href'), cache = await page.locator('#paquet').isHidden();
    var alb = await page.evaluate(function () { return JSON.parse(localStorage.getItem('cartes-album-4') || '{}'); });
    if (sans) ok(cache && !alb.paquets, quoi + ' : pas de paquet annoncé, le carton reste complet');
    else {
      ok(!cache && /cartes\/index\.html\?age=4$/.test(href || ''), quoi + ' : le paquet est offert, vers l’album des 4 ans (' + href + ')');
      ok(alb.paquets === 1 && alb.recus && alb.recus['echecs-4-etape-1'] === 1, quoi + ' : le paquet est posé dans l’album avec sa raison');
      await controler(j, 'bravo avec paquet');
      // refaire le dernier défi de l'étape ne redonne pas de paquet
      await toucher(j, '#refaire'); await jouerDefi(j); await pause(page, 300);
      alb = await page.evaluate(function () { return JSON.parse(localStorage.getItem('cartes-album-4') || '{}'); });
      ok(alb.paquets === 1 && await page.locator('#paquet').isHidden(), quoi + ' : refaire l’étape ne redonne pas de paquet');
    }
    ok(await page.locator('#retour').getAttribute('href') === '../jeux/', quoi + ' : le lien retour mène à ../jeux/');
    ok(!j.erreursJeu().length, quoi + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
});

scene('retour du navigateur et rechargement', async function (nav, base) {
  var j = await ouvrir(nav, base, { sansAller: true, memo: { son: true, fait: { 4: { 0: 1 }, 7: {} }, etapes: {}, niveau: 1 } }), page = j.page;
  await page.goto(base + 'jeux/'); await aller(j);
  await ouvrirDefi(j, 4, 1);
  var x = await situation(page); await jouerCoup(j, x.coup, x.sel); await pause(page, 400);
  await page.goBack(); await pause(page, 400);
  ok(/jeu-echecs\/$/.test(page.url().split(/[?#]/)[0]) && await ecran(page) === 'carte', 'retour en plein défi : on revient au chemin du royaume, sans quitter le jeu (' + page.url().replace(base, '') + ', écran ' + await ecran(page) + ')');
  if (/jeu-echecs/.test(page.url())) {
    await page.goBack(); await pause(page, 400);
    ok(/jeu-echecs\/$/.test(page.url().split(/[?#]/)[0]) && await ecran(page) === 'accueil', 'retour sur le chemin : on revient au choix de l’âge (' + await ecran(page) + ')');
    await page.goBack(); await pause(page, 400);
    ok(/jeux\/$/.test(page.url()), 'retour sur l’accueil : on quitte le jeu vers la page d’avant (' + page.url().replace(base, '') + ')');
    await page.goForward(); await page.waitForFunction(function () { return window.RoyaumeEchecs && document.body.dataset.ecran; }); await pause(page, 300);
    ok(await ecran(page) === 'accueil', 'revenir en avant : le jeu se rouvre sur l’accueil (' + await ecran(page) + ')');
  } else await aller(j);
  // recharger en plein défi : pas d'erreur, la progression est gardée, on retrouve le chemin de son âge
  await ouvrirDefi(j, 4, 0); await jouerDefi(j); await pause(page, 300); await toucher(j, '#suivant'); await pause(page, 400);
  x = await situation(page); await jouerCoup(j, x.coup, x.sel); await pause(page, 300);
  await page.reload(); await page.waitForFunction(function () { return window.RoyaumeEchecs && document.body.dataset.ecran; }); await pause(page, 400);
  var m = await memoLu(page), e = await ecran(page);
  ok(m && m.fait[4][0] === 1, 'rechargement en plein défi : le défi 1 reste noté');
  ok(e === 'carte' || e === 'jeu', 'rechargement en plein défi : on retrouve son chemin ou son défi, pas le choix de l’âge (' + e + ')');
  if (e === 'accueil') await toucher(j, '.age[data-age="4"]');
  await pause(page, 400);
  if (await ecran(page) === 'jeu') { await toucher(j, '#maison'); await pause(page, 450); }
  ok(await page.locator('.pas.fait').count() === 1 && await page.locator('.pas.prochain').getAttribute('data-defi') === '1', 'rechargement : le chemin montre le défi 1 fait et le défi 2 à faire');
  await toucher(j, '.pas[data-defi="1"]'); var fin = await jouerDefi(j);
  ok(fin.bravo, 'rechargement : le défi 2 se rejoue jusqu’au bout');
  // recharger sur le carton de réussite, puis pendant que l'adversaire réfléchit
  await page.reload(); await page.waitForFunction(function () { return window.RoyaumeEchecs && document.body.dataset.ecran; }); await pause(page, 300);
  ok(await page.evaluate(function () { return document.getElementById('voile').hidden; }), 'rechargement sur le carton : pas de carton fantôme');
  ok(!j.erreursJeu().length, 'retour et rechargement : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
  j = await ouvrir(nav, base, { memo: TOUT }); page = j.page;
  await ouvrirDefi(j, 7, 16);
  x = await situation(page); await jouerCoup(j, x.coup, x.sel); await pause(page, 150);
  await page.goBack(); await pause(page, 1500);      // l'adversaire allait jouer : rien ne doit se passer après le retour
  ok(await page.evaluate(function () { return window.RoyaumeEchecs.etat() === null; }) && await ecran(page) === 'carte', 'retour pendant que l’adversaire réfléchit : la partie s’arrête proprement');
  ok(!j.erreursJeu().length, 'retour pendant la partie : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('mouvements réduits', async function (nav, base) {
  var j = await ouvrir(nav, base, { calme: true, memo: TOUT }), page = j.page;
  for (var c of [[4, 0], [4, 3], [7, 4], [7, 8], [7, 12]]) {
    await ouvrirDefi(j, c[0], c[1]);
    var x = await jouerDefi(j, { erreur: true }); await pause(page, 300);
    ok(x.bravo, 'mouvements réduits : défi ' + (c[1] + 1) + ' des ' + c[0] + ' ans réussi');
    ok(await page.locator('#fete i').count() === 0, 'mouvements réduits : pas de pluie de confettis');
    var anim = await page.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).length; });
    ok(anim === 0, 'mouvements réduits : aucune animation ne tourne (' + anim + ')');
    await controler(j, 'calme ' + c[0] + 'ans d' + (c[1] + 1) + ' bravo');
    await toucher(j, '#versCarte'); await pause(page, 200);
  }
  ok(!j.erreursJeu().length, 'mouvements réduits : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

// la voix et le son : espions posés avant le jeu
function espions(mode) {
  var S = window.__voix = { dit: [], annule: 0, audio: 0 };
  var A = window.AudioContext; if (A) window.AudioContext = function () { S.audio++; return new A(); };
  if (mode === 'sans') { try { delete window.speechSynthesis; } catch (e) { /* rien */ } Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); try { delete window.SpeechSynthesisUtterance; } catch (e) { /* rien */ } window.SpeechSynthesisUtterance = undefined; return; }
  var voix = mode === 'anglais' ? [{ lang: 'en-US', name: 'Samantha' }, { lang: 'de-DE', name: 'Anna' }] : mode === 'aucune' ? [] : [{ lang: 'en-US', name: 'Samantha' }, { lang: 'fr-CA', name: 'Amélie' }, { lang: 'fr-FR', name: 'Thomas' }];
  var faux = { getVoices: function () { return voix; }, speak: function (u) { S.dit.push({ t: u.text, lang: u.lang, voix: u.voice && u.voice.lang }); }, cancel: function () { S.annule++; }, addEventListener: function () {}, speaking: false, pending: false };
  if (mode === 'casse') faux.speak = function () { throw new Error('voix en panne'); };
  Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true });
  window.SpeechSynthesisUtterance = function (t) { this.text = t; };
}
[['fr', 'une voix française'], ['anglais', 'pas de voix française'], ['aucune', 'aucune voix installée'], ['sans', 'speechSynthesis absent'], ['casse', 'la voix lève une exception']].forEach(function (c) {
  scene('voix : ' + c[1], async function (nav, base) {
    var j = await ouvrir(nav, base, { init: espions, initArg: c[0], memo: TOUT }), page = j.page;
    await ouvrirDefi(j, 4, 1);
    await pause(page, 200);
    var S = await page.evaluate(function () { return window.__voix; });
    if (c[0] === 'fr') {
      ok(S.dit.length >= 1 && /tour/.test(S.dit[S.dit.length - 1].t), c[1] + ' : la consigne des 4 ans est lue à voix haute (« ' + (S.dit.length ? S.dit[S.dit.length - 1].t : '') + ' »)');
      ok(S.dit.every(function (d) { return d.voix === 'fr-FR'; }), c[1] + ' : avec la voix fr-FR');
      ok(S.dit.every(function (d) { return !/[«»]/.test(d.t); }), c[1] + ' : sans lire les guillemets');
    }
    if (c[0] === 'anglais') ok(S.dit.length === 0, c[1] + ' : le jeu ne fait pas lire du français par une voix étrangère (' + S.dit.length + ' phrases dites)');
    if (c[0] === 'anglais' || c[0] === 'sans') ok(await page.locator('#redire').isHidden(), c[1] + ' : le bouton « écouter » est caché');
    else if (c[0] !== 'casse') ok(await page.locator('#redire').isVisible(), c[1] + ' : le bouton « écouter » est là');
    var x = await situation(page);
    if (x.interdit) { await jouerCoup(j, x.interdit, x.sel); await pause(page, 1400); }
    if (await page.locator('#redire').isVisible()) await toucher(j, '#redire');
    var fin = await jouerDefi(j); await pause(page, 300);
    ok(fin.bravo, c[1] + ' : le défi se joue jusqu’au bout');
    await controler(j, 'voix ' + c[0] + ' bravo');
    ok(!j.erreursJeu().length, c[1] + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  });
});
scene('son coupé', async function (nav, base) {
  var j = await ouvrir(nav, base, { init: espions, initArg: 'fr', memo: TOUT }), page = j.page;
  await toucher(j, '#son'); await pause(page, 100);
  ok(await page.locator('#son').getAttribute('aria-pressed') === 'true', 'son coupé : le bouton le montre');
  await ouvrirDefi(j, 4, 1);
  var x = await situation(page);
  if (x.interdit) { await jouerCoup(j, x.interdit, x.sel); await pause(page, 1400); }
  await jouerDefi(j); await pause(page, 300);
  var S = await page.evaluate(function () { return window.__voix; });
  ok(S.dit.length === 0 && S.audio === 0, 'son coupé : ni voix ni son pendant tout un défi (' + S.dit.length + ' phrases, ' + S.audio + ' sortie audio)');
  ok(await page.locator('#redire').isHidden(), 'son coupé : le bouton « écouter » ne reste pas là pour rien');
  ok((await memoLu(page)).son === false, 'son coupé : le choix est gardé');
  await page.reload(); await page.waitForFunction(function () { return window.RoyaumeEchecs && document.body.dataset.ecran; });
  ok(await page.locator('#son').getAttribute('aria-pressed') === 'true', 'son coupé : toujours coupé après rechargement');
  await toucher(j, '#son'); await pause(page, 100);
  S = await page.evaluate(function () { return window.__voix; });
  ok(S.audio === 1 && await page.locator('#son').getAttribute('aria-pressed') === 'false', 'son remis : le son revient');
  ok(!j.erreursJeu().length, 'son coupé : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

// la vraie partie : les vraies règles, jouées par des touchers sur des positions posées exprès
function caseNom(n) { return (8 - +n.charAt(1)) * 8 + (n.charCodeAt(0) - 97); }
scene('règles de la vraie partie', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: TOUT }), page = j.page;
  await ouvrirDefi(j, 7, 16);
  async function poser(fen) { await page.evaluate(function (f) { window.RoyaumeEchecs.position(f); }, fen); await pause(page, 150); }
  async function coup(de, a) { await toucherCase(j, caseNom(de)); await toucherCase(j, caseNom(a)); await pause(page, 200); }
  function lire(c) { return page.evaluate(function (i) { var p = window.RoyaumeEchecs.etat().s.sq[i]; return p ? (p.c === 'w' ? p.t : p.t.toLowerCase()) : '.'; }, caseNom(c)); }
  function bulle() { return page.evaluate(function () { return document.getElementById('texte').textContent; }); }
  function carton() { return page.evaluate(function () { return document.getElementById('voile').hidden ? '' : document.getElementById('bravoTitre').textContent + ' | ' + document.getElementById('bravoTexte').textContent; }); }
  // petit roque, grand roque
  await poser('4k3/8/8/8/8/8/8/R3K2R w KQ - 0 1'); await coup('e1', 'g1');
  ok(await lire('g1') === 'K' && await lire('f1') === 'R' && await lire('h1') === '.', 'petit roque : le roi va en g1, la tour en f1');
  await attendreLibre(page);
  await poser('4k3/8/8/8/8/8/8/R3K2R w KQ - 0 1'); await coup('e1', 'c1');
  ok(await lire('c1') === 'K' && await lire('d1') === 'R' && await lire('a1') === '.', 'grand roque : le roi va en c1, la tour en d1');
  await attendreLibre(page);
  // roque interdit : à travers une case attaquée, ou quand le roi est en échec ; l'aide explique
  await poser('4kr2/8/8/8/8/8/8/R3K2R w KQ - 0 1'); await coup('e1', 'g1');
  ok(await lire('e1') === 'K' && /roque/i.test(await bulle()), 'roque à travers une case attaquée : refusé et expliqué (« ' + await bulle() + ' »)');
  await poser('4r2k/8/8/8/8/8/8/R3K2R w KQ - 0 1'); await coup('e1', 'g1');
  ok(await lire('e1') === 'K' && /échec/i.test(await bulle()), 'roque en échec : refusé et expliqué (« ' + await bulle() + ' »)');
  // prise en passant
  await poser('4k3/8/8/3pP3/8/8/8/4K3 w - d6 0 1'); await coup('e5', 'd6');
  ok(await lire('d6') === 'P' && await lire('d5') === '.', 'prise en passant : le pion noir doublé est enlevé');
  await attendreLibre(page);
  await poser('4k3/8/8/3pP3/8/8/8/4K3 w - - 0 1'); await coup('e5', 'd6');
  ok(await lire('e5') === 'P' && await lire('d5') === 'p', 'prise en passant un coup trop tard : refusée');
  // promotion : au choix, et la sous-promotion marche
  await poser('8/4P1k1/8/8/8/8/P7/4K3 w - - 0 1'); await toucherCase(j, caseNom('e7')); await toucherCase(j, caseNom('e8')); await pause(page, 300);
  ok(await page.locator('#promoChoix button').count() === 4, 'promotion : quatre pièces au choix');
  await controler(j, 'partie promotion');
  await choisirPromo(j, 'le cavalier'); await pause(page, 200);
  ok(await lire('e8') === 'N', 'promotion en cavalier : le pion devient un cavalier');
  await attendreLibre(page);
  // une pièce clouée ne bouge pas, et l'aide dit pourquoi
  await poser('4r1k1/8/8/8/8/8/4B3/4K3 w - - 0 1'); await coup('e2', 'd3');
  ok(await lire('e2') === 'B' && /roi/.test(await bulle()), 'pièce clouée : refusé et expliqué (« ' + await bulle() + ' »)');
  await controler(j, 'partie piece clouee aide');
  // le roi ne va pas sur une case attaquée
  await poser('4r1k1/8/8/8/8/8/8/3K4 w - - 0 1'); await coup('d1', 'e1');
  ok(await lire('d1') === 'K' && /attaquée|échec/.test(await bulle()), 'roi sur une case attaquée : refusé et expliqué (« ' + await bulle() + ' »)');
  // en échec : seul un coup qui pare est permis
  await poser('4r1k1/8/8/8/8/8/3P4/R3K3 w - - 0 1'); await coup('d2', 'd3');
  ok(await lire('d2') === 'P' && /échec/.test(await bulle()), 'en échec, un coup qui ne pare pas : refusé et expliqué (« ' + await bulle() + ' »)');
  // reprendre son coup
  await poser('4k3/8/8/8/8/8/4P3/4K3 w - - 0 1'); await coup('e2', 'e4'); await attendreLibre(page);
  ok(await lire('e4') === 'P', 'le pion avance de deux cases à son premier coup');
  await toucher(j, '#annuler'); await pause(page, 200);
  ok(await lire('e2') === 'P' && await lire('e8') === 'k' && await page.evaluate(function () { return window.RoyaumeEchecs.etat().s.tour; }) === 'w', '« Reprendre » : mon coup et la réponse de l’adversaire sont défaits');
  // mat : la partie est gagnée
  await page.evaluate(function (c) { var m = JSON.parse(localStorage.getItem(c)); delete m.fait[7][16]; localStorage.setItem(c, JSON.stringify(m)); }, CLE);
  await poser('6k1/5ppp/8/8/8/8/8/R3K3 w - - 0 1'); await coup('a1', 'a8'); await pause(page, 1800);
  ok(/mat/i.test(await carton()) && /gagné/.test(await carton()), 'mat du couloir : la partie est gagnée (« ' + await carton() + ' »)');
  await controler(j, 'partie gagnee');
  await toucher(j, '#refaire'); await pause(page, 300);
  // pat : match nul, expliqué
  await poser('7k/8/5K2/6Q1/8/8/8/8 w - - 0 1'); await coup('g5', 'g6'); await pause(page, 1800);
  ok(/nul/i.test(await carton()) && /pat/.test(await carton()), 'pat : match nul expliqué (« ' + await carton() + ' »)');
  await controler(j, 'partie pat');
  await toucher(j, '#refaire'); await pause(page, 300);
  // plus assez de pièces : match nul
  await poser('7k/8/8/8/8/8/p7/K7 w - - 0 1'); await coup('a1', 'a2'); await pause(page, 1800);
  ok(/nul/i.test(await carton()) && /assez de pièces/.test(await carton()), 'roi contre roi : match nul expliqué (« ' + await carton() + ' »)');
  await toucher(j, '#refaire'); await pause(page, 300);
  // cinquante coups sans prise ni pion : match nul, avec la bonne explication
  await poser('7k/8/8/8/8/8/8/KR6 w - - 99 80'); await coup('b1', 'b2'); await pause(page, 1800);
  ok(/nul/i.test(await carton()) && /cinquante|50/i.test(await carton()), 'règle des cinquante coups : match nul avec la bonne explication (« ' + await carton() + ' »)');
  await toucher(j, '#refaire'); await pause(page, 300);
  ok(!j.erreursJeu().length, 'règles : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
  // perdre : contre le chevalier, en donnant sa dame et en ouvrant son roi (mat du lion)
  j = await ouvrir(nav, base, { memo: { son: true, fait: TOUT.fait, etapes: {}, niveau: 3 } }); page = j.page;
  await ouvrirDefi(j, 7, 16);
  await page.evaluate(function (f) { window.RoyaumeEchecs.position(f); }, 'rnbqkbnr/pppp1ppp/8/4p3/8/5P2/PPPPP1PP/RNBQKBNR w KQkq - 0 2'); await pause(page, 150);
  await toucherCase(j, caseNom('g2')); await toucherCase(j, caseNom('g4')); await pause(page, 2600);
  var t = await page.evaluate(function () { return document.getElementById('voile').hidden ? '' : document.getElementById('bravoTitre').textContent; });
  ok(/mat/i.test(t) && await page.locator('#bravo.revanche').count() === 1 && await page.locator('#suivant').isHidden(), 'mat du lion subi (f3, e5, g4, Dh4) : la partie est perdue, on propose la revanche (« ' + t + ' »)');
  await controler(j, 'partie perdue');
  await toucher(j, '#refaire'); await pause(page, 300);
  ok(await page.evaluate(function () { var J = window.RoyaumeEchecs.etat(); return J && !J.fini && J.s.tour === 'w' && J.s.sq.filter(Boolean).length === 32; }), 'revanche : une nouvelle partie commence');
  ok(!j.erreursJeu().length, 'partie perdue : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('aides qui expliquent', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: TOUT }), page = j.page;
  function bulle() { return page.evaluate(function () { return document.getElementById('texte').textContent; }); }
  // chaque type de défi : une erreur donne une phrase qui explique (pas seulement « essaie encore »)
  var vus = [];
  for (var c of [[4, 0], [4, 1], [4, 3], [4, 5], [4, 8], [7, 2], [7, 4], [7, 7], [7, 8], [7, 9], [7, 10], [7, 11], [7, 13]]) {
    await ouvrirDefi(j, c[0], c[1]);
    await attendreLibre(page);
    var x = await situation(page), avant = await bulle();
    if (x.type === 'trouve') await toucher(j, '#cartes button[data-t="' + x.fausse + '"]');
    else if (x.type === 'danger') await toucherCase(j, x.sures[0]);
    else if (x.faux) await jouerCoup(j, x.faux, x.sel);
    else await jouerCoup(j, x.interdit, x.sel);
    await pause(page, 300);
    var t = await bulle();
    vus.push(c[0] + ' ans défi ' + (c[1] + 1) + ' : ' + t);
    ok(t !== avant && t.length > 25 && !/^(Essaie encore|Non|Raté)/.test(t) && !/Essaie encore\.?$/.test(t), 'aide après une erreur, ' + c[0] + ' ans défi ' + (c[1] + 1) + ' (' + x.type + ') : elle explique (« ' + t + ' »)');
    ok(await page.locator('#bulle.alerte').count() === 1, 'aide après une erreur, ' + c[0] + ' ans défi ' + (c[1] + 1) + ' : la bulle le signale');
    await pause(page, 2800);
  }
  if (option('bavard')) vus.forEach(function (v) { dit('    ' + v); });
  // l'indice : il montre quelque chose, et trois erreurs le font venir tout seul
  await ouvrirDefi(j, 7, 11); await toucher(j, '#indice'); await pause(page, 200);
  ok(await page.locator('#calque .anneau, #calque .fleche').count() >= 1, 'indice (mat en un coup) : la pièce qui doit jouer est montrée');
  await toucher(j, '#indice'); await pause(page, 200);
  ok(await page.locator('#calque .fleche').count() >= 1, 'deuxième indice : le coup est montré par une flèche');
  await ouvrirDefi(j, 4, 0);
  x = await situation(page);
  await toucher(j, '#cartes button[data-t="' + x.fausse + '"]'); await pause(page, 1700); await toucher(j, '#cartes button[data-t="' + x.fausse + '"]'); await pause(page, 1700);
  ok(await page.locator('#cartes button.appel').count() === 1, 'qui est qui : après deux erreurs, la bonne carte se signale');
  ok(!j.erreursJeu().length, 'aides : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('variété', async function (nav, base) {
  // d'une visite à l'autre, les exercices ne sont pas toujours les mêmes
  var vus = {}, n = 6;
  for (var e = 0; e < n; e++) {
    var j = await ouvrir(nav, base, { memo: TOUT }), page = j.page;
    for (var c of [[4, 0], [4, 1], [4, 5], [7, 8], [7, 9]]) {
      await ouvrirDefi(j, c[0], c[1]); await attendreLibre(page);
      var k = await page.evaluate(function () {
        var J = window.RoyaumeEchecs.etat();
        if (J.s) return window.Echecs.cle(J.s) + J.s.etoiles.join(',');
        return Array.prototype.map.call(document.querySelectorAll('#cartes button'), function (b) { return b.dataset.t; }).join('') + '?' + (J.m || J.defi.manches[J.manche]).cible;
      });
      (vus[c.join('-')] = vus[c.join('-')] || {})[k] = 1;
    }
    await j.ctx.close();
  }
  Object.keys(vus).forEach(function (c) { var v = Object.keys(vus[c]).length; ok(v >= 2, 'variété : le défi ' + (+c.split('-')[1] + 1) + ' des ' + c.split('-')[0] + ' ans change d’une visite à l’autre (' + v + ' départs différents en ' + n + ' visites)'); });
});

scene('souris et glisser', async function (nav, base) {
  var j = await ouvrir(nav, base, { tactile: false, memo: TOUT }), page = j.page;
  for (var c of [[4, 11], [7, 0], [7, 6], [7, 14]]) {
    await ouvrirDefi(j, c[0], c[1]);
    var x = await jouerDefi(j, { glisser: true });
    ok(x.bravo, 'glisser les pièces à la souris : défi ' + (c[1] + 1) + ' des ' + c[0] + ' ans réussi');
    await pause(page, 200);
  }
  // lâcher la pièce hors du plateau : elle revient, rien n'est joué
  await ouvrirDefi(j, 4, 1);
  x = await situation(page); var a = await centreCase(page, x.coup.de);
  await page.mouse.move(a.x, a.y); await page.mouse.down(); await page.mouse.move(a.x + 30, a.y - 30); await page.mouse.move(5, 5); await page.mouse.up(); await pause(page, 400);
  var e = await page.evaluate(function () { var J = window.RoyaumeEchecs.etat(); return { coups: J.coups, porte: document.querySelectorAll('.piece.porte').length }; });
  ok(e.coups === 0 && e.porte === 0, 'pièce lâchée hors du plateau : elle revient à sa place');
  ok(!j.erreursJeu().length, 'souris : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('partie entière contre le page', async function (nav, base) {
  // une vraie partie jouée par touchers du premier coup au mat (l'adversaire joue ses coups lui-même)
  var j = await ouvrir(nav, base, { memo: TOUT, taille: [1024, 768] }), page = j.page;
  await ouvrirDefi(j, 7, 16);
  var x = await jouerDefi(j, { promo: 'la dame' }); await pause(page, 500);
  var t = await page.evaluate(function () { return document.getElementById('bravoTitre').textContent + ' ' + document.getElementById('bravoTexte').textContent; });
  ok(x.bravo && /mat|nul/i.test(t), 'partie entière contre le page : elle va jusqu’au bout (« ' + t + ' »)');
  ok(!j.erreursJeu().length, 'partie entière : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

/* ───────── 3. la fluidité (--perf) ───────── */
function sondes() {
  var S = window.__sondes = { images: [], longues: [], touchers: [], compte: 0 };
  S.lancer = function () { var moi = S.compte = (S.compte || 0) + 1; requestAnimationFrame(function tour(t) { if (S.compte !== moi) return; S.images.push(t); requestAnimationFrame(tour); }); };
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { S.longues.push(Math.round(e.duration)); }); }).observe({ type: 'longtask', buffered: true }); } catch (e) { /* pas de mesure */ }
  // délai entre le toucher et l'image qui montre la réaction
  window.addEventListener('pointerdown', function (ev) {
    var t0 = ev.timeStamp;
    requestAnimationFrame(function () { setTimeout(function () { S.touchers.push(Math.round(performance.now() - t0)); }, 0); });
  }, true);
}
function mediane(t) { var s = t.slice().sort(function (a, b) { return a - b; }); return s.length ? s[Math.floor((s.length - 1) / 2)] : 0; }
async function fluiditeUne(nav, base) {
  var j = await ouvrir(nav, 'about:blank#', { memo: { son: true, fait: { 4: {}, 7: tousFaits(17) }, etapes: {}, niveau: 3 }, init: sondes, sansAller: true });
  j.base = base;
  var page = j.page, cdp = await j.ctx.newCDPSession(page), r = {};
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
  await cdp.send('Performance.enable');
  async function compteurs() { var m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(function (x) { m[x.name] = x.value; }); return m; }
  var c0;
  async function debut() { await page.evaluate(function () { var S = window.__sondes; S.images = []; S.longues = []; S.touchers = []; S.lancer(); }); c0 = await compteurs(); }
  async function fin(nom) {
    var c1 = await compteurs();
    var m = await page.evaluate(function () {
      var S = window.__sondes, t = S.images, d = [], i; S.compte += 1;
      for (i = 1; i < t.length; i++) d.push(t[i] - t[i - 1]);
      return { images: d.length, lentes: d.filter(function (x) { return x > 34; }).length, pire: d.length ? Math.round(Math.max.apply(null, d)) : 0, longues: S.longues.length, longueMax: S.longues.length ? Math.max.apply(null, S.longues) : 0, touchers: S.touchers.slice() };
    });
    var img = Math.max(1, m.images);
    r[nom] = { scriptParImage: Math.round((c1.ScriptDuration - c0.ScriptDuration) * 1000 / img * 100) / 100, travailParImage: Math.round((c1.TaskDuration - c0.TaskDuration) * 1000 / img * 100) / 100,
      imagesLentes: m.lentes, pireImage: m.pire, longues: m.longues, longueMax: m.longueMax, toucher: m.touchers.length ? mediane(m.touchers) : null, toucherMax: m.touchers.length ? Math.max.apply(null, m.touchers) : null };
  }
  await aller(j);
  await pause(page, 1500);
  // l'accueil : au repos, puis le toucher sur « 4 ans »
  await debut(); await pause(page, 2000); await toucher(j, '.age[data-age="4"]'); await pause(page, 1200); await fin('accueil');
  // en jeu, 4 ans : la tour et ses étoiles (cases qui battent, étoiles qui scintillent), trois coups et une erreur
  await toucher(j, '.pas[data-defi="0"]'); await jouerDefi(j); await pause(page, 600); await toucher(j, '#suivant'); await pause(page, 1500);
  await debut();
  var x = await situation(page);
  if (x.interdit) { await jouerCoup(j, x.interdit, x.sel); await pause(page, 1600); }
  x = await situation(page);
  var reste = await page.evaluate(function () { var J = window.RoyaumeEchecs.etat(); return window.Defis.resoudre(J.defi, J.s, J.reste, 400000).length; });
  if (reste > 1 && x.coup) { await jouerCoup(j, x.coup, x.sel); await pause(page, 700); }
  await toucher(j, '#indice'); await pause(page, 900);
  await fin('jeu4');
  // la fête : le dernier coup, le carton, les confettis
  for (;;) {
    x = await situation(page); if (x.bravo || x.bloque) break;
    var s = await page.evaluate(function () { var J = window.RoyaumeEchecs.etat(); return window.Defis.resoudre(J.defi, J.s, J.reste, 400000).length; });
    if (s === 1) break;
    await jouerCoup(j, x.coup, x.sel); await pause(page, 500);
  }
  await debut(); x = await situation(page); if (x.coup) await jouerCoup(j, x.coup, x.sel); await pause(page, 4500); await fin('fete');
  // en jeu, 7 ans : la grande partie contre le chevalier (le plus fort), trois coups, un indice
  await toucher(j, '#versCarte'); await pause(page, 500); await toucher(j, '#changer'); await pause(page, 500);
  await toucher(j, '.age[data-age="7"]'); await pause(page, 600); await toucher(j, '.pas[data-defi="16"]'); await pause(page, 1500);
  await debut();
  for (var k = 0; k < 3; k++) {
    var c = [['e2', 'e4'], ['g1', 'f3'], ['f1', 'c4']][k];
    var libre = await page.evaluate(function (a) { var J = window.RoyaumeEchecs.etat(); return window.Echecs.coups(J.s, a.de).some(function (m) { return m.a === a.a; }); }, { de: caseNom(c[0]), a: caseNom(c[1]) });
    if (!libre) { x = await situation(page, { faible: true }); c = null; await jouerCoup(j, x.coup, x.sel); } else { await toucherCase(j, caseNom(c[0])); await toucherCase(j, caseNom(c[1])); }
    await attendreLibre(page, 30000); await pause(page, 500);
  }
  await toucher(j, '#indice'); await pause(page, 1200);
  await fin('partie');
  await j.ctx.close();
  return r;
}
async function fluidite(nav, base) {
  var essais = [];
  for (var e = 0; e < 3; e++) essais.push(await fluiditeUne(nav, base));
  var r = {};
  Object.keys(essais[0]).forEach(function (phase) {
    r[phase] = {};
    Object.keys(essais[0][phase]).forEach(function (k) { r[phase][k] = mediane(essais.map(function (x) { return x[phase][k]; }).filter(function (v) { return v != null; })); });
  });
  return r;
}

/* ───────── tout lancer ───────── */
(async function () {
  var serveur = await servir(), base = 'http://127.0.0.1:' + serveur.address().port + '/', nav = await chromium.launch(), t0 = Date.now();
  try {
    if (!SEUL) {
      if (!SCENE && !option('sans-parcours')) {
        var tailles = VITE ? [TAILLES[0]] : option('taille') ? [String(option('taille')).split('x').map(Number)] : TAILLES;
        for (var k = 0; k < tailles.length; k++) {
          dit('— parcours complet ' + tailles[k].join('x') + ' (4 ans puis 7 ans, une erreur exprès par manche)');
          if (!nav.isConnected()) nav = await chromium.launch();      // le navigateur est tombé (machine chargée) : on en relance un
          try { await parcours(nav, base, tailles[k], { glisser: false, tactile: true }); } catch (e) { ok(false, 'parcours ' + tailles[k].join('x') + ' interrompu : ' + e.message.split('\n')[0] + ou(e)); }
        }
      }
      for (var s = 0; s < SCENES.length; s++) {
        if ((SCENE && SCENES[s].nom.indexOf(SCENE) < 0) || option('sans-scenes')) continue;
        dit('— ' + SCENES[s].nom);
        if (!nav.isConnected()) nav = await chromium.launch();
        try { await SCENES[s].f(nav, base); } catch (e) { ok(false, 'scène « ' + SCENES[s].nom + ' » interrompue : ' + e.message.split('\n')[0] + ou(e)); }
      }
    }
    if (PERF) {
      dit('— fluidité, processeur ralenti 4 fois (3 mesures, médiane)');
      var f = await fluidite(nav, base);
      Object.keys(f).forEach(function (p) {
        var m = f[p];
        dit('  ' + (p + '        ').slice(0, 8) + ' script ' + m.scriptParImage + ' ms/image · travail ' + m.travailParImage + ' ms/image · images lentes ' + m.imagesLentes + ' (pire ' + m.pireImage + ' ms) · longues tâches ' + m.longues + ' (max ' + m.longueMax + ' ms) · toucher → image ' + m.toucher + ' ms (max ' + m.toucherMax + ')');
      });
      var sortie = [option('perf'), option('perf-seule')].filter(function (x) { return typeof x === 'string'; })[0];
      if (sortie) fs.writeFileSync(sortie, JSON.stringify(f, null, 1));
      if (!option('racine')) {
        ok(f.accueil.longues === 0 && f.jeu4.longues === 0 && f.fete.longues === 0, 'fluidité : aucune longue tâche à l’accueil, en jeu (4 ans) ni pendant la fête');
        ok(f.partie.longueMax <= 120, 'fluidité : pendant la grande partie, aucune tâche de plus de 120 ms (max ' + f.partie.longueMax + ' ms)');
        ['accueil', 'jeu4', 'fete', 'partie'].forEach(function (p) { ok(f[p].toucher <= 100, 'fluidité : ' + p + ', toucher → image en 100 ms au plus (' + f[p].toucher + ' ms)'); });
      }
    }
  } finally { await nav.close(); serveur.close(); }
  dit('\n' + faits + ' vérifications, ' + echecs.length + ' échec(s), ' + nCapture + ' capture(s), ' + Math.round((Date.now() - t0) / 1000) + ' s');
  if (echecs.length) { dit('ÉCHECS :'); echecs.forEach(function (e) { dit('  ✗ ' + e); }); }
  process.exit(echecs.length ? 1 : 0);
})().catch(function (e) { console.error(e); process.exit(1); });
