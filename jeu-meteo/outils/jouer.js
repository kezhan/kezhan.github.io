#!/usr/bin/env node
// node jeu-meteo/outils/jouer.js [options]
// Joue vraiment à « La station météo » dans Chromium (Playwright), avec de vrais touchers : les missions des six étapes,
// jusqu'au bout, aux 6 tailles d'écran ; une erreur exprès à chaque manche (l'aide doit expliquer) ; puis les bêtises
// d'un enfant (taper partout, double toucher, deux doigts, retour, rechargement) et les pannes (sauvegarde abîmée,
// localStorage interdit, pas de paquet.js, pas de voix, son coupé, animations réduites).
// Relève : erreurs JavaScript et console, page qui déborde, élément hors écran ou recouvert, cibles < 44 px, texte coupé.
// Code de sortie 1 au moindre défaut. Lance son propre serveur (port libre) à la racine du site, ou prend --url.
//   --url http://hôte/jeu-meteo/   joue sur un serveur déjà lancé
//   --racine dossier               sert un autre dossier que ce dépôt (pour comparer avec une ancienne version)
//   --captures dossier             où ranger les images (par défaut : <tmp>/jeu-meteo-captures, hors du dépôt)
//   --polices dossier              dossier contenant baloo.css et ses .woff2 (sinon la police de secours du système)
//   --vite                         une seule taille (1180x820)
//   --taille 390x844               seulement cette taille
//   --etapes 0,1                   seulement ces étapes (0 : l'étoile, puis 1 à 5)
//   --tailles 1180x820,390x844     seulement ces tailles
//   --missions linge,radar         seulement ces missions, prises dans leur étape
//   --nouvelles                    seulement les six missions où l'on agit (linge, calendrier, ombres, vent, ballon, radar)
//   --souris                       joue à la souris (clics et glisser-déposer) au lieu du doigt
//   --sans-scenes                  seulement les parcours complets
//   --scenes [mot]                 seulement les bêtises et les pannes (celles dont le nom contient ce mot)
//   --perf [fichier.json]          ajoute les mesures de fluidité (processeur ralenti 4 fois, médiane de 3 passes)
//   --perf-seule [fichier.json]    rien que les mesures de fluidité ; à lancer sous : flock /tmp/claude-perf.lock node …
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), os = require('os');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(option('racine') || path.join(__dirname, '..', '..'));
var CAPTURES = path.resolve(typeof option('captures') === 'string' ? option('captures') : path.join(os.tmpdir(), 'jeu-meteo-captures'));
var POLICES = typeof option('polices') === 'string' ? path.resolve(option('polices')) : null;
var SOURIS = option('souris');
var PERF_SEULE = option('perf-seule'), PERF = option('perf') || PERF_SEULE;
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [1366, 768], [844, 390], [390, 844]];
if (option('vite')) TAILLES = [TAILLES[0]];
if (typeof option('tailles') === 'string') TAILLES = option('tailles').split(',').map(function (t) { return t.split('x').map(Number); });
if (typeof option('taille') === 'string') TAILLES = [option('taille').split('x').map(Number)];
var MIN = 44;

var defauts = [], controles = 0;
function defaut(ou, quoi) { var s = ou + ' : ' + quoi; if (defauts.indexOf(s) < 0) { defauts.push(s); console.log('  ✗ ' + s); } }
function ok(vrai, ou, quoi) { controles++; if (!vrai) defaut(ou, quoi); return vrai; }
function attendre(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

/* ───────── le serveur ───────── */
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png', svg: 'image/svg+xml', json: 'application/json', woff2: 'font/woff2' };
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

/* ───────── ouvrir le jeu ───────── */
// o : { taille, calme, sansPaquet, init (fonction lancée avant le jeu), argInit, memo (texte à poser dans meteo-progres) }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || TAILLES[0];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: 1, hasTouch: !SOURIS, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(); page.erreurs = [];
  if (SOURIS) page.touchscreen.tap = function (x, y) { return page.mouse.click(x, y); };
  page.on('pageerror', function (e) { page.erreurs.push('exception : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !(o.sansPaquet && /Failed to load resource/.test(m.text()))) page.erreurs.push('console : ' + m.text()); });
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) {
    var u = r.request().url(), f = POLICES && (/googleapis/.test(u) ? path.join(POLICES, 'baloo.css') : path.join(POLICES, path.basename(u.split('?')[0])));
    if (f && fs.existsSync(f)) r.fulfill({ status: 200, contentType: /css$/.test(f) ? 'text/css' : 'font/woff2', headers: { 'Access-Control-Allow-Origin': '*' }, body: fs.readFileSync(f) });
    else r.fulfill({ status: 200, contentType: 'text/css', body: '' });
  });
  if (o.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.fulfill({ status: 404, contentType: 'text/plain', body: 'absent' }); });
  // on écoute ce que le jeu dit et joue, sans rien faire entendre
  await page.addInitScript(function () {
    window.__dit = []; window.__notes = 0;
    try {
      if (window.speechSynthesis) { var s = window.speechSynthesis, vrai = s.speak; s.speak = function (u) { window.__dit.push(u.text); try { vrai.call(s, u); } catch (e) {} }; }
      var A = window.AudioContext || window.webkitAudioContext;
      if (A) { var co = A.prototype.createOscillator; A.prototype.createOscillator = function () { window.__notes++; return co.apply(this, arguments); }; var cb = A.prototype.createBufferSource; A.prototype.createBufferSource = function () { window.__notes++; return cb.apply(this, arguments); }; }
    } catch (e) {}
  });
  if (o.memo != null) await page.addInitScript(function (m) { try { if (!sessionStorage.getItem('__pose')) { localStorage.setItem('meteo-progres', m); sessionStorage.setItem('__pose', '1'); } } catch (e) {} }, o.memo);
  if (o.init) await page.addInitScript(o.init, o.argInit);
  await page.goto(base, { waitUntil: 'load' });
  try { await page.evaluate(function () { return document.fonts && document.fonts.ready.then(function () { return 1; }); }); } catch (e) {}
  await attendre(350);
  return page;
}

/* ───────── dans la page : trouver une cible, contrôler un écran ───────── */
// d : sélecteur CSS, ou { opt: valeur } (un bouton du pupitre), { terre: saison }, { zone: région }, { c: 'soleil'|'mer'|'montagne'|'nuage' }, { vapeur: n }, { bouee: k }
function cible(d) {
  var e = null, x;
  if (typeof d === 'string') e = document.querySelector(d);
  else if (d.opt != null) { x = document.querySelectorAll('#options .opt'); for (var i = 0; i < x.length; i++) if (x[i].getAttribute('data-o') === d.opt) e = x[i]; }
  else if (d.pas != null) e = document.querySelector('#options [data-pas="' + d.pas + '"]');
  else if (d.terre) e = document.querySelector('#tableau .terre[data-s="' + d.terre + '"] .halo');
  else if (d.zone) e = document.querySelector('#tableau .zone[data-z="' + d.zone + '"] > circle');
  else if (d.vapeur != null) { x = document.querySelectorAll('#extra .vapeur:not(.froid) .touche'); e = x[d.vapeur] || null; }
  else if (d.bouee != null) e = document.querySelector('#extra .bouee[data-k="' + d.bouee + '"] .touche');
  else if (d.c) e = document.querySelector('#extra [data-c="' + d.c + '"]' + (d.c === 'nuage' ? '' : '.touche')) || document.querySelector('#extra [data-c="' + d.c + '"]');
  if (!e) return null;
  var r = e.getBoundingClientRect(), W = innerWidth, H = innerHeight, p = document.getElementById('pupitre'), bas = H;
  if (e.closest('#paysage') && p && !p.hidden) bas = p.getBoundingClientRect().top;
  var g = Math.max(r.left, 0), dr = Math.min(r.right, W), h = Math.max(r.top, 0), b = Math.min(r.bottom, bas);
  var cx = (g + dr) / 2, cy = (h + b) / 2, vu = document.elementFromPoint(cx, cy), cible = e.closest('[data-c], .terre, .zone, button, a') || e;
  return { x: cx, y: cy, l: r.left, t: r.top, w: r.width, h: r.height, vw: dr - g, vh: b - h, inerte: !!e.disabled,
    libre: !!vu && (cible.contains(vu) || vu.contains(cible)), dessus: vu ? (vu.id ? '#' + vu.id : vu.tagName + '.' + (vu.getAttribute('class') || '')) : 'rien' };
}
function controle(MIN) {
  var W = innerWidth, H = innerHeight, d = [], de = document.documentElement, $ = function (i) { return document.getElementById(i); };
  function vis(e) { if (e.closest('[hidden]')) return false; var r = e.getBoundingClientRect(), cs = getComputedStyle(e); return r.width > 0 && r.height > 0 && cs.visibility !== 'hidden' && cs.display !== 'none'; }
  function nom(e) { return (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.getAttribute('class') ? '.' + e.getAttribute('class').split(' ').join('.') : '')) + (e.getAttribute('data-o') ? '[' + e.getAttribute('data-o') + ']' : '') + (e.getAttribute('data-s') || e.getAttribute('data-z') || e.getAttribute('data-c') ? '[' + (e.getAttribute('data-s') || e.getAttribute('data-z') || e.getAttribute('data-c')) + (e.getAttribute('data-k') || '') + ']' : ''); }
  function R(e) { var r = e.getBoundingClientRect(); return { l: r.left, t: r.top, r: r.right, b: r.bottom, w: r.width, h: r.height }; }
  function dedans(e, quoi) { var r = R(e); if (r.l < -1 || r.t < -1 || r.r > W + 1 || r.b > H + 1) d.push(quoi + ' hors écran ' + nom(e) + ' (' + Math.round(r.l) + ',' + Math.round(r.t) + ' → ' + Math.round(r.r) + ',' + Math.round(r.b) + ' dans ' + W + 'x' + H + ')'); }
  function croise(a, b) { return a.l < b.r - 2 && b.l < a.r - 2 && a.t < b.b - 2 && b.t < a.b - 2; }
  if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1 || document.body.scrollWidth > W + 1) d.push('la page déborde (' + de.scrollWidth + 'x' + de.scrollHeight + ' pour ' + W + 'x' + H + ')');
  var p = $('pupitre'), haut = 0, bas = !p.hidden ? R(p).t : H, c = $('consigne');
  // cibles : taille et place
  Array.prototype.forEach.call(document.querySelectorAll('button, a[href], #tableau .terre .halo, #tableau .zone > circle'), function (e) {
    if (!vis(e) || e.disabled) return; if (e.closest('.tout, .antenne')) return;   // carte terminée ou rétrécie pour le bulletin : plus rien à toucher
    var r = R(e); if (Math.min(r.w, r.h) < MIN - 0.5) d.push('cible trop petite ' + nom(e.closest('.terre, .zone') || e) + ' ' + Math.round(r.w) + 'x' + Math.round(r.h));
    dedans(e, 'cible');
  });
  Array.prototype.forEach.call(document.querySelectorAll('#extra .touche'), function (e) {
    var g = e.closest('[data-c]'); if (!vis(e) || getComputedStyle(e).pointerEvents === 'none') return;
    var etape = $('paysage').getAttribute('data-cycle'), ca = g.getAttribute('data-c');
    if ((etape === '0' && ca !== 'soleil') || (etape === '1' && ca !== 'vapeur') || ((etape === '2' || etape === '3') && ca !== 'nuage') || (etape === '4' && ca !== 'bouee')) return;
    var r = R(e), w = Math.min(r.r, W) - Math.max(r.l, 0), h = Math.min(r.b, bas) - Math.max(r.t, haut);
    if (Math.min(w, h) < MIN - 0.5) d.push('cible trop petite (partie visible) ' + nom(g) + ' ' + Math.round(w) + 'x' + Math.round(h));
  });
  // les bouées du cycle ne doivent pas se marcher dessus : le centre de chacune doit toucher la bonne
  Array.prototype.forEach.call(document.querySelectorAll('#extra .bouee .flotte'), function (e) {
    if (!vis(e)) return; var r = R(e), v = document.elementFromPoint((r.l + r.r) / 2, (r.t + r.b) / 2);
    if (!v || v.closest('.bouee') !== e.closest('.bouee')) d.push('bouée recouverte ' + nom(e.closest('.bouee')));
  });
  // blocs de texte : dans l'écran, pas coupés
  Array.prototype.forEach.call(document.querySelectorAll('#consigne, #bulle, #savoirTexte, #options .opt, .geste, #frise, .panneau, .carton, #tableau, #paquet, #barre > *'), function (e) { if (vis(e)) dedans(e, 'bloc'); });
  Array.prototype.forEach.call(document.querySelectorAll('#texte, #bulleTexte, #savoirTexte, #options .opt, .age, .choix button, #paquet, .geste, #frise li, .ruban, h1, h2, #retour, #rejouer, #boum, .histoire, #bravoTexte'), function (e) {
    if (!vis(e)) return; var coupe = getComputedStyle(e).overflow !== 'visible';   // la police Baloo dépasse un peu de sa ligne : ce n'est pas un texte coupé
    if (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + (coupe ? 1 : Math.max(9, e.clientHeight * 0.4))) d.push('texte coupé ' + nom(e) + ' (' + e.scrollWidth + 'x' + e.scrollHeight + ' dans ' + e.clientWidth + 'x' + e.clientHeight + ')');
  });
  // boutons à halo (le halo dépasse exprès) : c'est leur texte qui doit tenir dedans
  Array.prototype.forEach.call(document.querySelectorAll('#missions button > b, #missions button > .ic, #continuer > span'), function (e) { if (!vis(e)) return; var r = R(e), q = R(e.parentNode); if (r.l < q.l - 1 || r.r > q.r + 1 || r.t < q.t - 1 || r.b > q.b + 1) d.push('texte coupé ' + nom(e.parentNode) + ' « ' + e.textContent + ' »'); });
  Array.prototype.forEach.call(document.querySelectorAll('.panneau, .carton'), function (e) { if (vis(e) && e.scrollHeight > e.clientHeight + 1) d.push('panneau à faire défiler ' + nom(e) + ' (' + e.scrollHeight + ' dans ' + e.clientHeight + ')'); });
  // textes des schémas SVG : dans leur cadre
  var T = $('tableau');
  if (vis(T)) { var rt = R(T); Array.prototype.forEach.call(T.querySelectorAll('text'), function (e) { if (!vis(e)) return; var r = R(e); if (r.l < rt.l - 1 || r.r > rt.r + 1 || r.t < rt.t - 1 || r.b > rt.b + 1) d.push('texte du schéma hors cadre « ' + e.textContent + ' »'); if (r.h < 9) d.push('texte du schéma illisible (' + Math.round(r.h) + ' px) « ' + e.textContent + ' »'); }); }
  // rien ne se chevauche
  var blocs = [];
  Array.prototype.forEach.call(document.querySelectorAll('#barre > *'), function (e) { if (vis(e)) blocs.push(e); });
  var i, j;
  for (i = 0; i < blocs.length; i++) for (j = i + 1; j < blocs.length; j++) if (croise(R(blocs[i]), R(blocs[j]))) d.push('chevauchement ' + nom(blocs[i]) + ' / ' + nom(blocs[j]));
  if (vis(T)) {
    if (vis(c) && croise(R(T), R(c))) d.push('le schéma passe sous la consigne');
    if (!p.hidden && R(T).b > R(p).t + 2) d.push('le schéma passe sous le pupitre');
    blocs.forEach(function (e) { if (e !== c && croise(R(T), R(e))) d.push('le schéma passe sous ' + nom(e)); });
  }
  var bu = $('bulle');
  if (vis(bu)) { if (vis(c) && croise(R(bu), R(c))) d.push('la bulle d’aide recouvre la consigne'); var hautP = window.innerHeight - p.offsetHeight; /* le pupitre glisse en arrivant : on prend sa place finale */ if (!p.hidden && R(bu).b > hautP + 2 && R(bu).t < hautP) d.push('la bulle d’aide recouvre le pupitre'); }
  var opts = [].slice.call(document.querySelectorAll('#options .opt')).filter(vis);
  for (i = 0; i < opts.length; i++) for (j = i + 1; j < opts.length; j++) if (croise(R(opts[i]), R(opts[j]))) d.push('boutons qui se chevauchent ' + nom(opts[i]) + ' / ' + nom(opts[j]));
  // le pupitre ne mange pas l'écran ; Lou reste visible quand on l'habille
  if (!p.hidden && R(p).h > H * 0.56) d.push('le pupitre occupe ' + Math.round(R(p).h / H * 100) + ' % de la hauteur');
  if (document.body.getAttribute('data-ecran') === 'jeu' && $('paysage').getAttribute('data-vue') === 'lou') {
    var tete = document.querySelector('#lou .tete'), rl = R(tete), pieds = R(document.querySelector('#lou .corps'));
    if (rl.t < (vis(c) ? R(c).b : 0) - 2) d.push('la tête de Lou passe sous la consigne'); if (pieds.b > bas + 2) d.push('les pieds de Lou passent sous le pupitre'); if (rl.l < 0 || rl.r > W) d.push('Lou sort de l’écran');
  }
  return d;
}
async function verifier(page, ou) {
  // les arrivées (bulle, « à retenir », pupitre, schéma) rebondissent : on mesure une fois posées, même si la machine est chargée
  await page.evaluate(function () {
    if (!document.getAnimations) return;
    var fin = document.getAnimations().filter(function (a) { var e = a.effect && a.effect.target, t = a.effect && a.effect.getComputedTiming(); return e && e.closest && e.closest('#bulle, #savoir, #savoirTexte, #pupitre, #tableau, #bravo') === e && t && isFinite(t.endTime) && a.playState === 'running'; }).map(function (a) { return a.finished.catch(function () {}); });
    return Promise.race([Promise.all(fin), new Promise(function (r) { setTimeout(r, 2000); })]).then(function () {});
  });
  var d = await page.evaluate(controle, MIN); controles++;
  d.forEach(function (x) { defaut(ou, x); });
  page.erreurs.splice(0).forEach(function (x) { defaut(ou, x); });
}
async function photo(page, nom) { if (!CAPTURES) return; try { await page.screenshot({ path: path.join(CAPTURES, nom + '.png') }); } catch (e) {} }
// un vrai toucher au milieu de la partie visible de la cible ; signale une cible absente ou recouverte
async function toucher(page, d, ou, o) {
  o = o || {};
  var r = await page.evaluate(cible, d);
  if (!r) { if (!o.discret) defaut(ou, 'cible introuvable ' + JSON.stringify(d)); return false; }
  if (!r.libre && !o.discret) defaut(ou, 'cible recouverte ' + JSON.stringify(d) + ' par ' + r.dessus);
  await page.touchscreen.tap(r.x, r.y);
  return true;
}
// Un vrai glisser au doigt (événements tactiles du navigateur), du centre de la cible « de » jusqu'au point ou à la cible « vers ».
async function glisser(page, de, vers, ou) {
  var a = de.x != null ? de : await page.evaluate(cible, de), b = vers.x != null ? vers : await page.evaluate(cible, vers);
  if (!a || !b) { defaut(ou, 'glisser : cible introuvable ' + JSON.stringify(a ? vers : de)); return false; }
  if (SOURIS) {
    await page.mouse.move(a.x, a.y); await page.mouse.down();
    for (var k = 1; k <= 8; k++) { await page.mouse.move(a.x + (b.x - a.x) * k / 8, a.y + (b.y - a.y) * k / 8); await attendre(16); }
    await page.mouse.up(); return true;
  }
  if (!page.cdp) page.cdp = await page.context().newCDPSession(page);
  function pt(x, y) { return [{ x: Math.round(x), y: Math.round(y), id: 1 }]; }
  await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pt(a.x, a.y) });
  for (var i = 1; i <= 8; i++) { await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pt(a.x + (b.x - a.x) * i / 8, a.y + (b.y - a.y) * i / 8) }); await attendre(16); }
  await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  return true;
}
// où toucher le thermomètre (ou celui du bocal) pour lire la valeur v
function pointThermo(v) {
  var sv = document.querySelector('#tableau > svg'), r = sv.getBoundingClientRect(), bocal = sv.classList.contains('t-bocal');
  return { x: r.left + r.width * (bocal ? 92 / 560 : 130 / 260), y: r.top + r.height * (bocal ? (372 - (v + 20) * 2.2) / 432 : (392 - (v + 20) * 5.6) / 480) };
}
function etat(page) {
  return page.evaluate(function () {
    var $ = function (i) { return document.getElementById(i); }, b = document.body;
    return { ecran: b.getAttribute('data-ecran'), type: b.getAttribute('data-type'), savoir: !$('pupitre').hidden && !$('savoir').hidden, bulle: $('bulle').hidden ? '' : $('bulleTexte').textContent,
      texte: $('texte').textContent, savoirTexte: $('savoirTexte').textContent, pas: document.querySelectorAll('#pas li.fait').length, cycle: $('paysage').getAttribute('data-cycle'),
      temps: $('paysage').getAttribute('data-temps'), saison: $('paysage').getAttribute('data-saison'), options: [].map.call(document.querySelectorAll('#options .opt[data-o]'), function (x) { return x.getAttribute('data-o'); }) };
  });
}
async function jusqua(page, test, ms, pas) {
  var fin = Date.now() + (ms || 4000), e;
  for (;;) { e = await etat(page); if (test(e)) return e; if (Date.now() > fin) return null; await attendre(pas || 60); }
}
// la manche en cours : celle que le jeu a préparée (tirage au hasard compris), sinon celle de missions.js
function manche(page, age, i, k) {
  return page.evaluate(function (a) { var M = window.METEO, m = M.enCours || M[a[0]][a[1]].manches[a[2]]; return JSON.parse(JSON.stringify({ m: m, cycle: M[m.etapes || 'CYCLE'], arc: M.ARC })); }, [age, i, k]);
}

/* ───────── les jeux où l'on agit (gestes.js) ───────── */
async function agir(page, m, ou, o, aideOk) {
  var j, e, v;
  async function opt(x, pause) { await toucher(page, { opt: String(x) }, ou); await attendre(pause || 90); }
  async function aide(quoi) { e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, quoi); await attendre(520); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide'); }
  if (!o.erreur || m.type === 'calendrier' || m.acte === 'etendre' || m.acte === 'rentrer' || m.but) await photo(page, o.nom + '-debut');
  if (m.type === 'linge') {
    if (m.options) {
      if (o.erreur) { await opt('pluie'); await aide('la pluie'); }
      for (j = 0; j < 3 && !(await etat(page)).savoir; j++) { await opt(j % 2 ? 'vent' : 'soleil', 420); if (await page.evaluate(function () { return document.getElementById('tableau').getAttribute('data-n') === '0'; })) break; }
    } else for (j = 0; j < 4; j++) { await toucher(page, '#tableau .habit[data-k="' + j + '"]', ou); await attendre(650); if (j === 1) await photo(page, o.nom + '-milieu'); }
  } else if (m.type === 'calendrier') {
    for (j = 0; j < 5; j++) {
      if (o.erreur && j === 1) { await opt(m.options.filter(function (x) { return x !== m.jours[1]; })[0]); await aide('un autre temps'); }
      await opt(m.jours[j], 950);
    }
  } else if (m.type === 'tours') {
    if (o.erreur) { await opt(m.tours[0]); await opt(m.tours[0]); await opt(m.tours[0]); await opt(m.tours[0]); await opt('valider'); await aide('une tour trop haute'); for (j = 0; j < 4; j++) await opt('enlever'); }
    for (j = 0; j < 5; j++) await opt(m.jours[j]);
    await opt('valider');
  } else if (m.type === 'ombre' || m.type === 'souffle') {
    v = m.v; if (o.erreur && !m.but) { await opt('valider'); await aide('valider sans régler'); }
    while (v !== m.cible) { j = m.cible > v ? 1 : -1; await opt(j, 70); v += j; }
    if (!m.but) await opt('valider');
  } else if (m.type === 'ballon') {
    var C = await page.evaluate(function () { return METEO.cheminBallon(METEO.enCours); });
    if (o.erreur) { await opt(1, 900); await opt(-1, 900); if (m.depart + m.vents[1] !== m.but) { await aide('se poser à côté'); await opt(1, 900); for (j = 0; j < 9 && !/début|start/.test((await etat(page)).bulle); j++) await opt(0, 250); await attendre(1500); ok(await page.evaluate(function (d) { var t = document.getElementById('tableau'); return t.getAttribute('data-h') === '0' && t.getAttribute('data-x') === String(d); }, m.depart), ou, 'le ballon sorti de la carte ne revient pas au départ'); } }
    for (j = 0; j < C.length; j++) { await opt(C[j], 260); if (j === 2) { await attendre(700); await photo(page, o.nom + '-milieu'); } }
  } else if (m.type === 'radar') {
    if (o.erreur) { await opt('valider'); await aide('valider sans régler'); }
    if (m.quoi === 'lieu') { for (j = m.b[0]; j < m.cible[0]; j++) await opt('d', 60); for (j = m.b[1]; j < m.cible[1]; j++) await opt('b', 60); for (j = m.b[1]; j > m.cible[1]; j--) await opt('h', 60); }
    else for (j = m.quoi === 'heure' ? (m.cible - m.tb) / 30 : m.cible / 10 - 1; j > 0; j--) await opt(1, 60);
    await photo(page, o.nom + '-place'); await opt('valider');
  }
}

/* ───────── jouer une manche comme un enfant ───────── */
// o.erreur : se tromper une fois d'abord (l'aide doit apparaître et expliquer)
var POSE = 660;      // le temps qu'un enfant met à regarder avant de toucher
async function jouerManche(page, age, i, k, ou, o) {
  o = o || {};
  var x = await manche(page, age, i, k), m = x.m, e, j, v, mauvais, aide;
  await attendre(POSE);
  await verifier(page, ou + ' (début)');
  function aideOk(e, quoi) {
    ok(!!e && e.bulle.length > 24 && !/^Essaie encore/.test(e.bulle), ou, 'après une erreur (' + quoi + '), pas d’aide qui explique : « ' + (e ? e.bulle : '') + ' »');
    ok(!!e && !e.savoir, ou, 'une erreur (' + quoi + ') fait gagner');
  }
  if (m.type === 'choix') {
    if (o.erreur) { mauvais = m.options.filter(function (z) { return z !== m.bon; })[0]; await toucher(page, { opt: mauvais }, ou); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, mauvais); await attendre(520); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide'); }
    else await photo(page, o.nom + '-debut');
    await toucher(page, { opt: m.bon }, ou);
  } else if (m.type === 'multi') {
    if (o.erreur) { mauvais = m.options.filter(function (z) { return m.bons.indexOf(z) < 0; })[0]; await toucher(page, { opt: mauvais }, ou); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, mauvais); await attendre(520); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide'); }
    else await photo(page, o.nom + '-debut');
    for (j = 0; j < m.bons.length; j++) {
      // sans erreur exprès, le premier habit est glissé jusqu'à Lou au lieu d'être touché
      if (j === 0 && m.genre === 'habit' && !o.erreur) { await glisser(page, { opt: m.bons[0] }, '#lou', ou); await attendre(200); ok(await page.evaluate(function (h) { return document.getElementById('lou').classList.contains('p-' + h); }, m.bons[0]), ou, 'l’habit glissé jusqu’à Lou n’est pas enfilé'); }
      else await toucher(page, { opt: m.bons[j] }, ou);
      await attendre(140);
    }
  } else if (m.type === 'regle' && m.cible == null) {
    // pas de « Valider » : il suffit d'amener le thermomètre du bon côté. Avec les boutons, ou (sans erreur exprès) en le faisant glisser.
    var grand = m.tab.k === 'bocal' ? 20 : 5, petit = m.tab.petit || m.tab.k === 'bocal' ? 5 : 1, but = m.dessus != null ? m.dessus : m.sous; v = m.tab.v;
    async function aller(z) { while (v !== z) { j = z - v; j = j >= grand ? grand : j <= -grand ? -grand : j > 0 ? petit : -petit; await toucher(page, { pas: j }, ou); v += j; await attendre(70); } }
    if (o.erreur && m.sous != null && m.dessus != null) { await aller(m.sous + 5); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, 'dépasser'); await attendre(520); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide'); }
    else await photo(page, o.nom + '-debut');
    if (o.erreur) await aller(but);
    else {
      await glisser(page, await page.evaluate(pointThermo, v), await page.evaluate(pointThermo, but), ou); await attendre(120);
      j = +await page.evaluate(function () { return document.querySelector('#tableau > svg').getAttribute('aria-valuenow'); });
      ok(Math.abs(j - but) <= (m.tab.k === 'bocal' ? 5 : 1), ou, 'le thermomètre glissé au doigt montre ' + j + ' au lieu de ' + but); v = j; await aller(but);
    }
  } else if (m.type === 'peins') {
    var noms = x.arc.map(function (c) { return c[0]; });
    if (o.erreur) { await toucher(page, { opt: noms[3] }, ou); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, noms[3]); await attendre(520); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide'); }
    else await photo(page, o.nom + '-debut');
    for (j = 0; j < noms.length; j++) { await toucher(page, { opt: noms[j] }, ou); await attendre(380); if (j === 3) await photo(page, o.nom + '-milieu'); }
  } else if (m.type === 'carte' && m.libre) {
    var cotes = ['nord', 'ouest', 'est', 'sud'];
    if (o.erreur) { await toucher(page, { opt: m.palette[0] }, ou); await attendre(90); await toucher(page, { zone: 'nord' }, ou); await attendre(400); await toucher(page, '#valider', ou); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, 'passer à l’antenne trop tôt'); await attendre(520); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide'); }
    for (j = o.erreur ? 1 : 0; j < 3; j++) { await toucher(page, { opt: m.palette[j] }, ou); await attendre(90); await toucher(page, { zone: cotes[j] }, ou); await attendre(90); }
    // le dernier pictogramme est glissé jusqu'à l'île, et « À l'antenne ! » touché tout de suite après : le toucher doit compter
    await glisser(page, { opt: m.palette[3] }, { zone: 'sud' }, ou);
    ok(await page.evaluate(function () { return document.querySelector('#tableau .zone[data-z="sud"]').classList.contains('plein'); }), ou, 'le pictogramme glissé sur le sud de l’île n’est pas posé');
    if (!o.erreur) await photo(page, o.nom + '-debut');
    await toucher(page, '#valider', ou);
    e = await jusqua(page, function (s) { return s.savoir; }, 1200); ok(!!e, ou, '« À l’antenne ! » touché juste après un glisser est ignoré'); if (!e) await toucher(page, '#valider', ou);
    e = await jusqua(page, function (s) { return s.savoir; }, 3000);
    ok(!!e && /^Bonjour/.test(e.savoirTexte) && /Au nord, /.test(e.savoirTexte) && /Au sud, /.test(e.savoirTexte) && /Bonne journée/.test(e.savoirTexte), ou, 'le bulletin présenté est incomplet : « ' + (e && e.savoirTexte) + ' »');
    ok(await page.evaluate(function () { return document.getElementById('lou').classList.contains('p-micro'); }), ou, 'Lou n’a pas son micro');
  } else if (m.type === 'regle') {
    if (o.erreur) { await toucher(page, '#valider', ou); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, 'valider sans régler'); await attendre(520); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide'); }
    else await photo(page, o.nom + '-debut');
    v = m.tab.v;
    while (v !== m.cible) { j = m.cible - v; j = j >= 5 ? 5 : j <= -5 ? -5 : j > 0 ? 1 : -1; await toucher(page, { pas: j }, ou); v += j; await attendre(70); }
    await toucher(page, '#valider', ou);
  } else if (m.type === 'ordre') {
    if (o.erreur) { mauvais = m.options.filter(function (z) { return z !== m.ordre[0]; })[0]; await toucher(page, { opt: mauvais }, ou); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, mauvais); await attendre(520); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide'); }
    else await photo(page, o.nom + '-debut');
    for (j = 0; j < m.ordre.length; j++) { await toucher(page, { opt: m.ordre[j] }, ou); await attendre(160); }
  } else if (m.type === 'orbite') {
    if (o.erreur) { mauvais = ['ete', 'automne', 'hiver', 'printemps'].filter(function (z) { return z !== m.bon; })[0]; await toucher(page, { terre: mauvais }, ou); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, mauvais); await attendre(520); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide'); }
    else await photo(page, o.nom + '-debut');
    await toucher(page, { terre: m.bon }, ou);
  } else if (m.type === 'carte') {
    var zones = Object.keys(m.bulletin), faux = m.palette.filter(function (z) { return z !== m.bulletin[zones[0]]; })[0];
    if (o.erreur) {
      await toucher(page, '#valider', ou); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, 'présenter une carte vide');
      await toucher(page, { opt: faux }, ou); await attendre(100); await toucher(page, { zone: zones[0] }, ou); await attendre(100);
    }
    for (j = o.erreur ? 1 : 0; j < zones.length; j++) { await toucher(page, { opt: m.bulletin[zones[j]] }, ou); await attendre(90); await toucher(page, { zone: zones[j] }, ou); await attendre(90); }
    if (o.erreur) {
      await toucher(page, '#valider', ou); await attendre(560); e = await etat(page); aideOk(e, 'un mauvais pictogramme'); await verifier(page, ou + ' (aide)'); await photo(page, o.nom + '-aide');
      await toucher(page, { opt: m.bulletin[zones[0]] }, ou); await attendre(90); await toucher(page, { zone: zones[0] }, ou); await attendre(90);
    } else await photo(page, o.nom + '-debut');
    await toucher(page, '#valider', ou);
  } else if (/^(linge|calendrier|tours|ombre|souffle|ballon|radar)$/.test(m.type)) {
    await agir(page, m, ou, o, aideOk);
  } else if (m.type === 'info') {
    if (m.tab && m.tab.k === 'orbite') for (j = 0; j < 4; j++) { await toucher(page, { terre: ['ete', 'automne', 'hiver', 'printemps'][j] }, ou); await attendre(620); if (j === 1) { await verifier(page, ou + ' (bulle)'); await photo(page, o.nom + '-bulle'); } }
    await photo(page, o.nom + '-debut');
    await toucher(page, '#observe', ou);
    e = await jusqua(page, function (s) { return s.pas > k || s.ecran !== 'jeu'; }, 3000);
    ok(!!e, ou, '« J’ai bien observé » ne fait pas avancer');
    return;
  } else if (m.type === 'cycle') {
    var C = x.cycle, etape, n;
    for (etape = 0; etape < C.length; etape++) {
      var ouE = ou + ' étape ' + (etape + 1);
      e = await jusqua(page, function (s) { return s.cycle === String(etape) && !s.savoir; }, 4000); ok(!!e, ouE, 'l’étape ne démarre pas');
      await attendre(POSE); await verifier(page, ouE + ' (début)');
      if (o.erreur) {
        await toucher(page, C[etape].cible === 'soleil' ? { c: 'mer' } : { c: 'soleil' }, ouE, { discret: true }); e = await jusqua(page, function (s) { return s.bulle; }, 1500); aideOk(e, 'toucher autre chose');
        await attendre(520); await verifier(page, ouE + ' (aide)'); await photo(page, o.nom + '-e' + (etape + 1) + '-aide');
      } else await photo(page, o.nom + '-e' + (etape + 1) + '-debut');
      for (n = 0; n < C[etape].n; n++) {
        if (C[etape].geste === 'chauffe') await toucher(page, { c: 'soleil' }, ouE);
        else if (C[etape].geste === 'refroidit') { await attendre(n ? 150 : 2500); await toucher(page, { vapeur: 0 }, ouE); }
        else if (C[etape].geste === 'pousse' || C[etape].geste === 'pleut') { await attendre(n ? 1500 : 300); await toucher(page, { c: 'nuage' }, ouE); }
        else { await toucher(page, { bouee: n }, ouE); await attendre(500); }
        await attendre(160);
      }
      e = await jusqua(page, function (s) { return s.savoir; }, 8000);
      if (!ok(!!e, ouE, 'l’étape ne se termine pas')) return;
      await attendre(650); await verifier(page, ouE + ' (à retenir)'); await photo(page, o.nom + '-e' + (etape + 1) + '-savoir');
      ok(e.savoirTexte.length > 30, ouE, 'rien de précis à retenir : « ' + e.savoirTexte + ' »');
      await toucher(page, '#continuer', ouE);
    }
    e = await jusqua(page, function (s) { return s.pas > k || s.ecran !== 'jeu'; }, 3000);
    ok(!!e, ou, 'le cycle ne passe pas à la suite');
    return;
  }
  e = await jusqua(page, function (s) { return s.savoir; }, 4000);
  if (!ok(!!e, ou, 'la bonne réponse ne fait pas avancer (' + m.type + ')')) return;
  ok(e.savoirTexte.length > 12, ou, 'rien de précis à retenir : « ' + e.savoirTexte + ' »');
  if (m.ap && m.ap.t) ok(e.temps === m.ap.t, ou, 'le paysage ne montre pas « ' + m.ap.t + ' » après la bonne réponse (' + e.temps + ')');
  await attendre(650); await verifier(page, ou + ' (à retenir)'); await photo(page, o.nom + '-savoir');
  await toucher(page, '#continuer', ou);
  e = await jusqua(page, function (s) { return !s.savoir || s.ecran !== 'jeu'; }, 3000);
  ok(!!e, ou, '« Continuer » ne fait pas avancer');
}

// Aller à une étape depuis l'accueil.
async function allerEtape(page, e, ou) {
  await toucher(page, '.age[data-age="' + (e < 2 ? '4' : '7') + '"]', ou); var x = await jusqua(page, function (s) { return s.ecran === 'carte'; }, 3000); if (!ok(!!x, ou, 'la carte des missions ne s’ouvre pas')) return false;
  await attendre(450); await toucher(page, '#marches [data-e="' + e + '"]', ou); await attendre(450);
  return ok(await page.evaluate(function (e) { return document.querySelector('#marches .ici').getAttribute('data-e') === String(e); }, e), ou, 'l’étape ' + e + ' ne s’ouvre pas');
}
/* ───────── un parcours : les missions d'une étape, de l'accueil à la dernière fête ───────── */
async function parcours(nav, base, etape, taille, o) {
  o = o || {};
  var T = taille.join('x'), ou0 = 'étape ' + etape + ' ' + T + (o.calme ? ' (calme)' : ''), pre = 'e' + etape + '-' + T + (o.calme ? '-calme' : '');
  var page = await ouvrir(nav, base, { taille: taille, calme: o.calme }), filtre = typeof option('missions') === 'string' ? option('missions').split(',') : null;
  try {
    await verifier(page, ou0 + ' accueil'); if (!etape) await photo(page, pre + '-0-accueil');
    if (!await allerEtape(page, etape, ou0)) return;
    await verifier(page, ou0 + ' carte'); await photo(page, pre + '-0-carte');
    var liste = await page.evaluate(function (e) { return METEO.ETAPES[e].l.map(function (x) { var m = METEO[x[0]][x[1]]; return { s: x[0], i: x[1], id: m.id, n: m.manches.length, nv: x[1] > 7 }; }); }, etape), i, k, e, tout = !filtre && !option('nouvelles') && !o.une, suite = false;
    for (i = 0; i < liste.length; i++) {
      var x = liste[i]; if (filtre && filtre.indexOf(x.id) < 0 || option('nouvelles') && !x.nv || o.une && i) { suite = false; continue; }
      if (!suite) { e = await etat(page); if (e.ecran !== 'carte') { await toucher(page, '#versCarte', ou0); await jusqua(page, function (s) { return s.ecran === 'carte'; }, 3000); } await attendre(450); await toucher(page, '#missions button[data-m="' + i + '"]', ou0); }
      e = await jusqua(page, function (s) { return s.ecran === 'jeu'; }, 3000); if (!ok(!!e, ou0 + ' ' + x.id, 'la mission ne démarre pas')) return;
      for (k = 0; k < x.n; k++) {
        var ou = ou0 + ' ' + x.id + '.' + (k + 1);
        e = await jusqua(page, function (s) { return s.ecran === 'jeu' && s.pas === k && !s.savoir; }, 4000);
        if (!ok(!!e, ou, 'la manche ne démarre pas')) return;
        await jouerManche(page, String(x.s), x.i, k, ou, { erreur: o.erreurs !== false, nom: pre + '-' + x.id + '-' + (k + 1) });
      }
      e = await jusqua(page, function (s) { return s.ecran === 'bravo'; }, 4000); if (!ok(!!e, ou0 + ' ' + x.id, 'pas de fête à la fin de la mission')) return;
      await attendre(700); await verifier(page, ou0 + ' fête ' + x.id); await photo(page, pre + '-' + x.id + '-fete');
      var f = await page.evaluate(function () { var p = document.getElementById('paquet'); return { paquet: !p.hidden, href: p.getAttribute('href'), suivant: !document.getElementById('suivant').hidden, titre: document.getElementById('bravoTitre').textContent, memo: localStorage.getItem('meteo-progres') }; });
      var memo = JSON.parse(f.memo || '{}'), fin = tout && i === liste.length - 1; ok(memo[x.s] && memo[x.s].faits.indexOf(x.i) >= 0, ou0 + ' fête ' + x.id, 'mission non gardée dans meteo-progres : ' + f.memo);
      ok(f.paquet === fin, ou0 + ' fête ' + x.id, fin ? 'le paquet de cartes n’est pas offert' : 'un paquet de cartes est offert trop tôt');
      if (f.paquet) ok(/cartes\/index\.html\?age=/.test(f.href || ''), ou0 + ' fête ' + x.id, 'adresse du paquet : ' + f.href);
      ok(/étape est finie|step is finished|Step complete/i.test(f.titre) === fin, ou0 + ' fête ' + x.id, 'titre de la fête : ' + f.titre);
      ok(f.suivant === (i < liste.length - 1 || fin && etape < 5), ou0 + ' fête ' + x.id, 'bouton « Suivant » ' + (f.suivant ? 'présent' : 'absent'));
      suite = i < liste.length - 1; if (suite && tout) await toucher(page, '#suivant', ou0); else suite = false;
      console.log('  ✓ ' + ou0 + ' ' + x.id);
    }
    if (tout) {
      if (etape < 5) { await toucher(page, '#suivant', ou0); await attendre(700); ok(await page.evaluate(function (e) { return document.body.getAttribute('data-ecran') === 'carte' && document.querySelector('#marches .ici').getAttribute('data-e') === String(e + 1) && document.querySelector('#marches [data-e="' + e + '"]').classList.contains('faite'); }, etape), ou0, 'l’étape suivante ne s’ouvre pas'); await toucher(page, '#marches [data-e="' + etape + '"]', ou0); }
      else await toucher(page, '#versCarte', ou0);
      await attendre(600); await verifier(page, ou0 + ' carte finie'); await photo(page, pre + '-9-carte-finie');
      ok(await page.evaluate(function () { return document.querySelectorAll('#missions button.fait').length; }) === liste.length, ou0, 'toutes les missions ne sont pas marquées réussies');
    }
  } catch (err) { defaut(ou0, 'le robot s’est arrêté : ' + err.message.split('\n')[0]); }
  finally { await verifier(page, ou0 + ' fin').catch(function () {}); await page.context().close(); }
}

/* ───────── les bêtises d'un enfant et les pannes ───────── */
var TOUT = JSON.stringify({ son: true, 4: { faits: [0, 1, 2, 3, 4, 5, 6, 7], etoiles: {} }, 7: { faits: [0, 1, 2, 3, 4, 5, 6, 7], etoiles: {} } });
// Ouvrir une mission (sa série et son numéro dans la série), depuis l'accueil ou depuis la carte : on passe par son étape.
async function ouvrirMission(page, age, i, ou) {
  var x = await page.evaluate(function (a) { var r = null; METEO.ETAPES.forEach(function (E, e) { E.l.forEach(function (y, k) { if (String(y[0]) === a[0] && y[1] === a[1]) r = [e, k]; }); }); return r; }, [age, i]);
  await toucher(page, '#marches [data-e="' + x[0] + '"]', ou); await attendre(500);
  await toucher(page, '#missions button[data-m="' + x[1] + '"]', ou); var e = await jusqua(page, function (s) { return s.ecran === 'jeu'; }, 3000); ok(!!e, ou, 'la mission ' + age + '/' + i + ' ne s’ouvre pas'); await attendre(POSE);
}
async function entrer(page, age, i, ou) {
  await toucher(page, '.age[data-age="' + (age === '4' ? '4' : '7') + '"]', ou); await jusqua(page, function (s) { return s.ecran === 'carte'; }, 3000); await attendre(550);
  await ouvrirMission(page, age, i, ou);
}
// aller à la manche k d'une mission en jouant juste
async function avancer(page, age, i, k, ou) { for (var j = 0; j < k; j++) { await jusqua(page, function (s) { return s.pas === j && !s.savoir; }, 4000); await jouerManche(page, age, i, j, ou + ' (en route)', { nom: 'x' }); } await jusqua(page, function (s) { return s.pas === k && !s.savoir; }, 4000); await attendre(POSE); }
async function taperPartout(page, ou, sauf) {
  // une grille de touchers sur tout ce qui n'est pas une réponse : rien ne doit être gagné
  var pts = await page.evaluate(function (sauf) {
    var W = innerWidth, H = innerHeight, p = [], x, y, e, B = Array.prototype.map.call(document.querySelectorAll('#options .opt' + (sauf ? ', ' + sauf : '')), function (b) { return b.getBoundingClientRect(); });
    // au doigt, le navigateur donne un toucher tombé juste à côté d'un bouton à ce bouton : c'est une réponse, pas un toucher au hasard
    function frole(x, y) { return B.some(function (r) { return x > r.left - 16 && x < r.right + 16 && y > r.top - 16 && y < r.bottom + 16; }); }
    for (y = 70; y < H - 6; y += Math.max(38, H / 14)) for (x = 12; x < W - 6; x += Math.max(38, W / 14)) {
      e = document.elementFromPoint(x, y); if (!e) continue;
      if (e.closest('#barre button, #retour, #options .opt, #continuer' + (sauf ? ', ' + sauf : ''))) continue;
      if (frole(x, y)) continue;
      p.push([x, y]);
    }
    return p;
  }, sauf || '');
  // on s'arrête à la première victoire : un toucher de plus tomberait sur « Continuer » et la cacherait
  var e, j; for (j = 0; j < pts.length; j++) { await page.touchscreen.tap(pts[j][0], pts[j][1]); e = await etat(page); if (e.savoir || e.ecran !== 'jeu') break; }
  await attendre(900);
  if (j === pts.length) e = await etat(page);
  ok(e.ecran === 'jeu' && !e.savoir, ou, 'taper partout (' + pts.length + ' touchers hors réponses) fait gagner');
  return e;
}
async function scenes(nav, base) {
  var page, e, ou, cdp, r, a, b;
  async function scene(nom, o, fn) {
    if (typeof option('scenes') === 'string' && nom.indexOf(option('scenes')) < 0) return;
    ou = 'scène « ' + nom + ' »'; console.log('  · ' + nom);
    page = await ouvrir(nav, base, o);
    try { await fn(); await verifier(page, ou); } catch (err) { defaut(ou, 'le robot s’est arrêté : ' + err.message.split('\n')[0]); }
    await page.context().close();
  }

  // 1. taper n'importe où ne fait jamais gagner
  var hasard = [['4', 0, 0, 'choix'], ['4', 2, 0, 'multi'], ['7', 0, 2, 'regle'], ['7', 3, 4, 'ordre'], ['7', 5, 1, 'orbite'], ['7', 6, 0, 'carte'], ['7', 3, 3, 'cycle'], ['7', 7, 0, 'compte'],
    ['4', 0, 4, 'pluie à fabriquer'], ['4', 1, 4, 'thermomètre à glisser'], ['4', 4, 1, 'arc à colorier'], ['7', 3, 0, 'bocal'], ['7', 0, 6, 'courbe'], ['7', 6, 4, 'bulletin libre']];
  for (var h = 0; h < hasard.length; h++) await scene('taper partout, ' + hasard[h][3], { memo: TOUT }, async function () {
    var x = hasard[h]; await entrer(page, x[0], x[1], ou); await avancer(page, x[0], x[1], x[2], ou);
    await taperPartout(page, ou, x[3] === 'orbite' ? '.terre' : x[3] === 'carte' || x[3] === 'regle' ? '#valider' : x[3] === 'cycle' || x[3] === 'pluie à fabriquer' ? '[data-c="soleil"]' : '');
    if (x[3] === 'carte') { await toucher(page, '#valider', ou); await attendre(300); e = await etat(page); ok(!e.savoir, ou, 'une carte remplie au hasard est acceptée'); }
    if (x[3] === 'regle') { await toucher(page, '#valider', ou); await attendre(300); e = await etat(page); ok(!e.savoir, ou, 'valider sans régler est accepté'); }
  });

  // 2. double toucher : sur la bonne réponse, sur « Continuer », sur « Suivant »
  await scene('double toucher', { memo: TOUT }, async function () {
    await entrer(page, '4', 0, ou);
    var m = (await manche(page, '4', 0, 0)).m; r = await page.evaluate(cible, { opt: m.bon });
    await page.touchscreen.tap(r.x, r.y); await page.touchscreen.tap(r.x, r.y); await page.touchscreen.tap(r.x, r.y);
    e = await jusqua(page, function (s) { return s.savoir; }, 3000); ok(!!e && e.pas === 0, ou, 'trois touchers sur la bonne réponse : état ' + JSON.stringify(e && { pas: e.pas, savoir: e.savoir }));
    await attendre(700); r = await page.evaluate(cible, '#continuer');
    // le double toucher sur « Continuer » ne doit ni sauter une manche ni répondre à la suivante
    await page.touchscreen.tap(r.x, r.y); await attendre(60); await page.touchscreen.tap(r.x, r.y); await attendre(90); await page.touchscreen.tap(r.x, r.y);
    await attendre(900); e = await etat(page);
    ok(e.pas === 1 && !e.savoir && !e.bulle, ou, 'double toucher sur « Continuer » : manche ' + (e.pas + 1) + ', gagnée=' + e.savoir + ', aide=« ' + e.bulle + ' »');
    ok(await page.evaluate(function () { return !document.querySelector('#options .non, #options .oui'); }), ou, 'le double toucher sur « Continuer » a répondu à la manche suivante');
    // on finit la mission, puis double toucher sur « Suivant »
    for (var k = 1; k < 5; k++) { await jusqua(page, function (s) { return s.pas === k && !s.savoir; }, 4000); await jouerManche(page, '4', 0, k, ou, { nom: 'x' }); }
    await jusqua(page, function (s) { return s.ecran === 'bravo'; }, 4000); await attendre(700);
    r = await page.evaluate(cible, '#suivant'); await page.touchscreen.tap(r.x, r.y); await attendre(70); await page.touchscreen.tap(r.x, r.y); await attendre(100); await page.touchscreen.tap(r.x, r.y);
    await attendre(900); e = await etat(page);
    ok(e.ecran === 'jeu' && e.pas === 0 && !e.savoir && !e.bulle, ou, 'double toucher sur « Suivant » : ' + JSON.stringify({ ecran: e.ecran, pas: e.pas, savoir: e.savoir, bulle: e.bulle }));
    ok(await page.evaluate(function () { return !document.querySelector('#options .non, #options .oui'); }), ou, 'le double toucher sur « Suivant » a répondu à la première manche');
  });
  await scene('double toucher sur « J’ai bien observé »', { memo: TOUT }, async function () {
    await entrer(page, '7', 4, ou); r = await page.evaluate(cible, '#observe');
    await page.touchscreen.tap(r.x, r.y); await attendre(60); await page.touchscreen.tap(r.x, r.y); await attendre(90); await page.touchscreen.tap(r.x, r.y);
    await attendre(900); e = await etat(page);
    ok(e.pas === 1 && !e.savoir && !e.bulle, ou, 'manche ' + (e.pas + 1) + ', gagnée=' + e.savoir + ', aide=« ' + e.bulle + ' »');
  });

  // 3. deux doigts en même temps sur deux réponses
  await scene('deux doigts', { memo: TOUT }, async function () {
    await entrer(page, '4', 1, ou); cdp = await page.context().newCDPSession(page);
    var m = (await manche(page, '4', 1, 0)).m, faux = m.options.filter(function (z) { return z !== m.bon; });
    a = await page.evaluate(cible, { opt: m.bon }); b = await page.evaluate(cible, { opt: faux[0] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }, { x: b.x, y: b.y, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await attendre(700); e = await etat(page); ok(e.ecran === 'jeu' && e.pas === 0, ou, 'état incohérent après deux doigts');
    // un doigt reste posé sur une mauvaise réponse pendant qu'un autre touche la bonne
    b = await page.evaluate(cible, { opt: faux[1] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: b.x, y: b.y, id: 1 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: b.x, y: b.y, id: 1 }, { x: a.x, y: a.y, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [{ x: b.x, y: b.y, id: 1 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await attendre(600); if (!(await etat(page)).savoir) await toucher(page, { opt: m.bon }, ou, { discret: true });
    e = await jusqua(page, function (s) { return s.savoir; }, 3000); ok(!!e, ou, 'la manche ne peut plus être gagnée après deux doigts');
    // pincer pour zoomer ne doit pas agrandir la page
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: 300, y: 300, id: 1 }, { x: 400, y: 300, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: 200, y: 300, id: 1 }, { x: 500, y: 300, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    ok(await page.evaluate(function () { return !window.visualViewport || Math.abs(visualViewport.scale - 1) < 0.01; }), ou, 'la page se laisse zoomer au pincement');
  });

  // 4. sauvegardes abîmées
  var abimes = ['{', 'null', '[]', '42', '"x"', '{"4":{"faits":"abc"},"7":{"faits":{}}}', '{"son":"non","4":{"faits":[99,-1,"x",1.5,0,0,0],"etoiles":{"0":99,"1":-3,"2":"beaucoup"}},"7":{"faits":[7],"etoiles":null}}',
    '{"4":{"faits":[0],"etoiles":[]},"7":{"faits":null}}', '{"son":0,"4":{"faits":[0,1,2,3,4,5,6,7,8,9,1e9],"etoiles":{"0":1e9}},"7":{"faits":[0,1],"etoiles":{"0":2.5,"1":null}}}'];
  for (var s = 0; s < abimes.length; s++) await scene('sauvegarde abîmée ' + abimes[s].slice(0, 46), { memo: abimes[s] }, async function () {
    for (var z = 0; z < 2; z++) {
      var ag = z ? '7' : '4';
      await toucher(page, '.age[data-age="' + ag + '"]', ou); e = await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); ok(!!e, ou, 'la carte ne s’ouvre pas (' + ag + ' ans)'); await attendre(500);
      r = await page.evaluate(function () { var bs = [].slice.call(document.querySelectorAll('#missions button')); return { n: bs.length, ouverts: bs.filter(function (x) { return !x.disabled; }).length, premier: !bs[0].disabled, etoiles: bs.map(function (x) { return x.querySelector('.et').textContent.length; }) }; });
      ok(r.n === 5 && r.premier && r.ouverts === 5 && r.etoiles.every(function (x) { return x <= 3; }), ou, 'carte incohérente (' + ag + ' ans) : ' + JSON.stringify(r));
      await verifier(page, ou + ' carte ' + ag);
      if (!z) await toucher(page, '#changer', ou); await attendre(600);
    }
    await toucher(page, '#missions button[data-m="0"]', ou); await jusqua(page, function (x) { return x.ecran === 'jeu'; }, 3000);
    for (var k = 0; k < 7; k++) { await jusqua(page, function (x) { return x.pas === k && !x.savoir; }, 4000); await jouerManche(page, '7', 0, k, ou, { nom: 'x' }); }
    e = await jusqua(page, function (x) { return x.ecran === 'bravo'; }, 4000); ok(!!e, ou, 'pas de fête');
    r = await page.evaluate(function () { try { var m = JSON.parse(localStorage.getItem('meteo-progres')); return Array.isArray(m[7].faits) && m[7].faits.indexOf(0) >= 0 && Array.isArray(m[4].faits) && m[7].etoiles[0] >= 1 && m[7].etoiles[0] <= 3 && typeof m.son === 'boolean'; } catch (x) { return false; } });
    ok(r, ou, 'la sauvegarde n’est pas réparée après une mission : ' + await page.evaluate(function () { return localStorage.getItem('meteo-progres'); }));
  });

  // 4 bis. une partie d'avant les étapes : les huit missions de chaque série sont faites ; rien n'est perdu, il reste la nouvelle mission de chaque étape
  await scene('ancienne sauvegarde complète', { memo: JSON.stringify({ son: true, 4: { faits: [0, 1, 2, 3, 4, 5, 6, 7], etoiles: { 0: 3 } }, 7: { faits: [0, 1, 2, 3, 4, 5, 6, 7], etoiles: { 0: 2 } }, 9: { faits: [0, 1, 2, 3, 4, 5, 6, 7], etoiles: { 0: 1 } } }) }, async function () {
    await toucher(page, '.age[data-age="7"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500);
    for (var e6 = 0; e6 < 6; e6++) {
      await toucher(page, '#marches [data-e="' + e6 + '"]', ou); await attendre(450);
      r = await page.evaluate(function (e) { var b = [].slice.call(document.querySelectorAll('#missions button')), i = b.findIndex(function (x) { return x.classList.contains('ici'); }); return { faits: b.filter(function (x) { return x.classList.contains('fait'); }).length, nouvelle: i >= 0 && METEO.ETAPES[e].l[i][1] > 7 }; }, e6);
      ok(r.faits === 4 && r.nouvelle, ou, 'étape ' + e6 + ' : ' + JSON.stringify(r));
    }
    await photo(page, 'scene-ancienne-sauvegarde');
  });

  // 5. localStorage interdit (il lève une exception), de deux façons
  var interdits = [function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('interdit', 'SecurityError'); } }); },
    function () { Storage.prototype.getItem = Storage.prototype.setItem = Storage.prototype.removeItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; }];
  for (var q = 0; q < 2; q++) await scene('localStorage interdit (' + (q ? 'getItem/setItem lèvent' : 'accès refusé') + ')', { init: interdits[q] }, async function () {
    await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500); await toucher(page, '#missions button.ici', ou);
    for (var i = 0; i < 5; i++) {
      for (var k = 0; k < [5, 6, 4, 3, 5][i]; k++) { await jusqua(page, function (x) { return x.ecran === 'jeu' && x.pas === k && !x.savoir; }, 4000); await jouerManche(page, '4', [0, 1, 8, 2, 4][i], k, ou, { nom: 'x' }); }
      e = await jusqua(page, function (x) { return x.ecran === 'bravo'; }, 4000); ok(!!e, ou, 'pas de fête à la mission ' + (i + 1)); await attendre(750);
      if (i < 4) await toucher(page, '#suivant', ou);
    }
    ok(await page.evaluate(function () { return document.getElementById('paquet').hidden; }), ou, 'un paquet est annoncé alors que rien ne peut être gardé');
    await toucher(page, '#son', ou); await toucher(page, '#versCarte', ou); e = await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000);
    ok(!!e && await page.evaluate(function () { return document.querySelectorAll('#missions button.fait').length; }) === 5, ou, 'la progression de la séance est perdue');
  });

  // 6. paquet.js manquant (404)
  await scene('paquet.js absent', { sansPaquet: true }, async function () {
    await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500); await toucher(page, '#missions button.ici', ou);
    for (var i = 0; i < 5; i++) {
      for (var k = 0; k < [5, 6, 4, 3, 5][i]; k++) { await jusqua(page, function (x) { return x.ecran === 'jeu' && x.pas === k && !x.savoir; }, 4000); await jouerManche(page, '4', [0, 1, 8, 2, 4][i], k, ou, { nom: 'x' }); }
      e = await jusqua(page, function (x) { return x.ecran === 'bravo'; }, 4000); ok(!!e, ou, 'pas de fête à la mission ' + (i + 1)); await attendre(750);
      if (i < 4) await toucher(page, '#suivant', ou);
    }
    ok(await page.evaluate(function () { return !window.Paquet && document.getElementById('paquet').hidden; }), ou, 'le lien du paquet est montré sans paquet.js');
    await verifier(page, ou + ' fête'); await photo(page, 'scene-sans-paquet-fete');
  });
  // le paquet n'est donné qu'une fois, même en refaisant la mission
  await scene('paquet donné une seule fois', { memo: JSON.stringify({ son: true, 4: { faits: [0, 1, 2, 8], etoiles: {} }, 7: { faits: [], etoiles: {} } }) }, async function () {
    await entrer(page, '4', 4, ou);
    for (var tour = 0; tour < 2; tour++) {
      for (var k = 0; k < 5; k++) { await jusqua(page, function (x) { return x.ecran === 'jeu' && x.pas === k && !x.savoir; }, 4000); await jouerManche(page, '4', 4, k, ou, { nom: 'x' }); }
      await jusqua(page, function (x) { return x.ecran === 'bravo'; }, 4000); await attendre(750);
      r = await page.evaluate(function () { return { vu: !document.getElementById('paquet').hidden, album: JSON.parse(localStorage.getItem('cartes-album-4') || '{}').paquets }; });
      ok(r.vu === !tour && r.album === 1, ou, 'tour ' + (tour + 1) + ' : ' + JSON.stringify(r));
      if (!tour) await toucher(page, '#refaire', ou);
    }
  });

  // 7. retour, rechargement, onglet caché en cours de partie
  await scene('rechargement et retour en cours de partie', {}, async function () {
    await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500); await toucher(page, '#missions button.ici', ou);
    for (var k = 0; k < 5; k++) { await jusqua(page, function (x) { return x.ecran === 'jeu' && x.pas === k && !x.savoir; }, 4000); await jouerManche(page, '4', 0, k, ou, { nom: 'x' }); }
    await jusqua(page, function (x) { return x.ecran === 'bravo'; }, 4000); await attendre(750); await toucher(page, '#suivant', ou);
    await jusqua(page, function (x) { return x.ecran === 'jeu'; }, 3000); await jouerManche(page, '4', 1, 0, ou, { nom: 'x' });
    await page.reload({ waitUntil: 'load' }); await attendre(500); e = await etat(page); ok(e.ecran === 'accueil', ou, 'après rechargement : écran ' + e.ecran);
    await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500);
    r = await page.evaluate(function () { return { faits: document.querySelectorAll('#missions button.fait').length, ici: document.querySelector('#missions button.ici').getAttribute('data-m') }; });
    ok(r.faits === 1 && r.ici === '1', ou, 'progression après rechargement : ' + JSON.stringify(r));
    // bouton « missions » en pleine manche, puis on y revient
    await toucher(page, '#missions button.ici', ou); await jusqua(page, function (x) { return x.ecran === 'jeu'; }, 3000); await attendre(POSE);
    var m = (await manche(page, '4', 1, 0)).m; await toucher(page, { opt: m.options.filter(function (z) { return z !== m.bon; })[0] }, ou); await attendre(200);
    await toucher(page, '#maison', ou); e = await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); ok(!!e, ou, 'le bouton des missions ne ramène pas à la carte');
    await attendre(2800); e = await etat(page); ok(e.ecran === 'carte' && e.temps === 'soleil' && !e.bulle, ou, 'une minuterie de la manche quittée agit encore : ' + JSON.stringify({ temps: e.temps, bulle: e.bulle }));
    // lien retour : il mène aux jeux ; le retour arrière du navigateur ramène au jeu, qui marche encore
    var href = await page.evaluate(function () { return document.getElementById('retour').getAttribute('href'); }); ok(href === '../jeux/', ou, 'lien retour : ' + href);
    await toucher(page, '#retour', ou); await page.waitForURL(/\/jeux\//, { timeout: 5000 }).catch(function () { defaut(ou, 'le lien retour ne mène pas à ../jeux/'); });
    page.erreurs.splice(0);   // les erreurs de la page des jeux ne sont pas celles du jeu
    await page.goBack({ waitUntil: 'load' }); await attendre(600); page.erreurs.splice(0); e = await etat(page); ok(e.ecran === 'accueil' || e.ecran === 'carte', ou, 'après le retour arrière : écran ' + e.ecran);
    if (e.ecran === 'accueil') await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500);
    await toucher(page, '#missions button.ici', ou); e = await jusqua(page, function (x) { return x.ecran === 'jeu'; }, 3000); ok(!!e, ou, 'le jeu ne repart pas après le retour arrière');
  });
  await scene('onglet caché : plus rien ne tourne', { memo: TOUT }, async function () {
    await entrer(page, '4', 1, ou); await avancer(page, '4', 1, 2, ou);    // il neige
    r = await page.evaluate(function () { return new Promise(function (res) { var n = 0, vrai = CanvasRenderingContext2D.prototype.clearRect; CanvasRenderingContext2D.prototype.clearRect = function () { n++; return vrai.apply(this, arguments); }; setTimeout(function () { res(n); }, 700); }); });
    ok(r > 5, ou, 'la neige ne tombe pas (' + r + ' dessins en 0,7 s)');
    // à l'accueil et sur la carte, rien ne tombe : le canvas ne doit pas être redessiné
    await toucher(page, '#maison', ou); await attendre(3800);
    r = await page.evaluate(function () { return new Promise(function (res) { var n = 0, f = 0, vrai = CanvasRenderingContext2D.prototype.clearRect; CanvasRenderingContext2D.prototype.clearRect = function () { n++; return vrai.apply(this, arguments); }; setTimeout(function () { res(n); }, 700); }); });
    ok(r === 0, ou, 'le canvas est redessiné alors que rien ne tombe (' + r + ' fois en 0,7 s)');
  });

  // 8. animations réduites : tout reste jouable (cycle de l'eau et compte de l'orage compris)
  await scene('animations réduites, cycle de l’eau', { memo: TOUT, calme: true }, async function () {
    await entrer(page, '7', 3, ou); await avancer(page, '7', 3, 3, ou); await jouerManche(page, '7', 3, 3, ou, { nom: 'scene-calme-cycle' }); await jusqua(page, function (x) { return x.pas === 4; }, 3000); await jouerManche(page, '7', 3, 4, ou, { nom: 'scene-calme-ordre' });
    r = await page.evaluate(function () { return document.getAnimations ? document.getAnimations().filter(function (x) { return x.playState === 'running'; }).length : 0; }); ok(r === 0, ou, r + ' animation(s) tournent malgré prefers-reduced-motion');
  });
  await scene('animations réduites, orage', { memo: TOUT, calme: true }, async function () {
    await entrer(page, '7', 7, ou); await attendre(10600); e = await page.evaluate(function () { return { s: document.getElementById('secondes').textContent, b: document.getElementById('boum').textContent }; });
    ok(/^[69]$/.test(e.s) && /boum/i.test(e.b), ou, 'le compte des secondes ne va pas au bout : ' + JSON.stringify(e)); await photo(page, 'scene-calme-orage');
    await jouerManche(page, '7', 7, 0, ou, { nom: 'x' });
  });

  // 9. son coupé : plus une note, plus un mot ; et il le reste après rechargement
  await scene('son coupé', {}, async function () {
    await toucher(page, '#son', ou); await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500); await toucher(page, '#missions button.ici', ou);
    await jusqua(page, function (x) { return x.ecran === 'jeu'; }, 3000); await jouerManche(page, '4', 0, 0, ou, { erreur: true, nom: 'x' });
    r = await page.evaluate(function () { return { dit: window.__dit.length, notes: window.__notes, pressed: document.getElementById('son').getAttribute('aria-pressed') }; });
    ok(r.dit === 0 && r.notes === 0 && r.pressed === 'true', ou, 'son coupé mais ' + JSON.stringify(r));
    await page.reload({ waitUntil: 'load' }); await attendre(400);
    ok(await page.evaluate(function () { return document.getElementById('son').getAttribute('aria-pressed'); }) === 'true', ou, 'le son revient tout seul après rechargement');
    await toucher(page, '#son', ou); await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500); await toucher(page, '#missions button.ici', ou); await attendre(600);
    r = await page.evaluate(function () { return { dit: window.__dit.length, notes: window.__notes }; }); ok(r.dit > 0 && r.notes > 0, ou, 'son remis mais ' + JSON.stringify(r));
  });
  // à 4 ans, tout ce qui s'affiche est lu : consigne, aide, ce qu'on retient
  await scene('voix à 4 ans', {}, async function () {
    await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500); await toucher(page, '#missions button.ici', ou);
    await jusqua(page, function (x) { return x.ecran === 'jeu'; }, 3000); await attendre(POSE); e = await etat(page);
    await jouerManche(page, '4', 0, 0, ou, { erreur: true, nom: 'x' });
    r = await page.evaluate(function () { return window.__dit; });
    // la carte guide d'abord l'enfant vers la mission, puis la consigne est lue mot pour mot
    ok(r[0] === 'Touche la mission qui brille !', ou, 'la carte n’est pas lue : ' + JSON.stringify(r.slice(0, 3)));
    ok(r.length >= 4 && (r[1] === e.texte.replace(/[\u00a0\u202f]/g, ' ') || r[1] === e.texte), ou, 'la consigne n’est pas lue telle quelle : ' + JSON.stringify(r.slice(0, 3)));
    ok(r.every(function (x) { return !/[\u202f]/.test(x) && !/<|&[a-z]+;/.test(x); }), ou, 'texte lu avec des signes parasites : ' + JSON.stringify(r));
  });

  // 10. pas de voix : speechSynthesis absent ; présent mais sans voix française ; présent mais qui lève
  await scene('pas de synthèse vocale', { init: function () { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); delete window.SpeechSynthesisUtterance; } catch (e) {} } }, async function () {
    await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500); await toucher(page, '#missions button.ici', ou);
    await jusqua(page, function (x) { return x.ecran === 'jeu'; }, 3000); await jouerManche(page, '4', 0, 0, ou, { erreur: true, nom: 'scene-sans-voix' });
    ok(await page.evaluate(function () { return document.getElementById('redire').hidden; }), ou, 'le bouton « écouter » est montré sans synthèse vocale');
  });
  await scene('aucune voix française', { init: function () {
    var dit = window.__ditEn = []; var faux = { getVoices: function () { return [{ lang: 'en-US', name: 'Samantha' }, { lang: 'de-DE', name: 'Anna' }]; }, speak: function (u) { dit.push(u.text); }, cancel: function () {}, addEventListener: function () {}, speaking: false };
    try { Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true }); } catch (e) {}
  } }, async function () {
    await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500); await toucher(page, '#missions button.ici', ou);
    await jusqua(page, function (x) { return x.ecran === 'jeu'; }, 3000); await jouerManche(page, '4', 0, 0, ou, { erreur: true, nom: 'x' });
    r = await page.evaluate(function () { return { dit: window.__ditEn.length, redire: !document.getElementById('redire').hidden }; });
    ok(r.dit === 0 && !r.redire, ou, 'le français serait lu par une voix étrangère : ' + JSON.stringify(r));
  });
  await scene('synthèse vocale qui lève', { init: function () {
    var faux = { getVoices: function () { throw new Error('non'); }, speak: function () { throw new Error('non'); }, cancel: function () { throw new Error('non'); } };
    try { Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true }); } catch (e) {}
    try { Object.defineProperty(window, 'AudioContext', { value: function () { throw new Error('pas de son'); }, configurable: true }); } catch (e) {}
  } }, async function () {
    await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, function (x) { return x.ecran === 'carte'; }, 3000); await attendre(500); await toucher(page, '#missions button.ici', ou);
    await jusqua(page, function (x) { return x.ecran === 'jeu'; }, 3000); await jouerManche(page, '4', 0, 0, ou, { erreur: true, nom: 'x' });
    var rd = await page.evaluate(cible, '#redire'); if (rd) await page.touchscreen.tap(rd.x, rd.y);
  });

  // 11. d'une partie à l'autre, les exercices changent : ordre des réponses, place de la bonne, valeurs tirées
  await scene('variété des exercices', { memo: TOUT }, async function () {
    var vus = {}, places = {}, essais = 8;
    for (var t = 0; t < essais; t++) {
      for (var z = 0; z < 2; z++) {
        var ag = z ? '7' : '4', mi = z ? 0 : 1;
        if (t || z) { await page.reload({ waitUntil: 'load' }); await attendre(700); }
        await entrer(page, ag, mi, ou); var x = (await manche(page, ag, mi, 0)).m; e = await etat(page);
        var cle = ag + ':' + JSON.stringify([x.q, e.options]); vus[ag] = vus[ag] || {}; vus[ag][cle] = 1;
        places[ag] = places[ag] || {}; places[ag][e.options.indexOf(x.bon)] = 1;
      }
    }
    ['4', '7'].forEach(function (ag) {
      ok(Object.keys(vus[ag]).length >= 3, ou, ag + ' ans : en ' + essais + ' parties, la première manche n’a pris que ' + Object.keys(vus[ag]).length + ' forme(s)');
      ok(Object.keys(places[ag]).length >= 2, ou, ag + ' ans : la bonne réponse est toujours à la même place (' + Object.keys(places[ag]).join() + ')');
    });
  });
}

/* ───────── la fluidité, processeur ralenti 4 fois ───────── */
function mediane(t) { var s = t.slice().sort(function (a, b) { return a - b; }); return s[Math.floor(s.length / 2)]; }
async function fluidite(nav, base, fichier) {
  var PASSES = 3, DUREE = 3000, res = {};
  function note(nom, r) { (res[nom] = res[nom] || []).push(r); }
  async function mesure(page, cdp, nom, apres) {
    async function m() { var r = await cdp.send('Performance.getMetrics'), o = {}; r.metrics.forEach(function (x) { o[x.name] = x.value; }); return o; }
    await page.evaluate(function () {
      window.__f = []; window.__lt = []; window.__go = true;
      if (!window.__po) { try { window.__po = new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { window.__lt.push(e.duration); }); }); window.__po.observe({ entryTypes: ['longtask'] }); } catch (e) {} }
      requestAnimationFrame(function b(t) { window.__f.push(t); if (window.__go) requestAnimationFrame(b); });
    });
    var a = await m(); await attendre(DUREE); var z = await m();
    var r = await page.evaluate(function () { window.__go = false; var f = window.__f, pire = 0; for (var i = 1; i < f.length; i++) pire = Math.max(pire, f[i] - f[i - 1]); return { images: f.length, duree: f[f.length - 1] - f[0], pire: pire, longues: window.__lt.length, longueMax: window.__lt.length ? Math.max.apply(null, window.__lt) : 0 }; });
    var n = Math.max(1, r.images - 1), o = { ips: n / (r.duree / 1000), script: (z.ScriptDuration - a.ScriptDuration) * 1000 / n, style: (z.RecalcStyleDuration - a.RecalcStyleDuration + z.LayoutDuration - a.LayoutDuration) * 1000 / n, tache: (z.TaskDuration - a.TaskDuration) * 1000 / n, pire: r.pire, longues: r.longues, longueMax: r.longueMax };
    // le toucher : du doigt posé jusqu'à l'image qui montre la réaction
    if (apres) {
      await page.evaluate(function () {
        window.__tap = null; var t0 = 0;
        window.addEventListener('touchstart', function (e) { t0 = e.timeStamp; }, { capture: true, once: true, passive: true });
        window.addEventListener('click', function () { var tc = performance.now(); requestAnimationFrame(function () { requestAnimationFrame(function () { window.__tap = { clic: tc - t0, image: performance.now() - t0 }; }); }); }, { capture: true, once: true });
      });
      var c = await page.evaluate(cible, apres); await page.touchscreen.tap(c.x, c.y);
      for (var i = 0; i < 60; i++) { var t = await page.evaluate(function () { return window.__tap; }); if (t) { o.clic = t.clic; o.reaction = t.image; break; } await attendre(50); }
    }
    note(nom, o);
  }
  for (var p = 0; p < PASSES; p++) {
    for (var s = 0; s < 4; s++) {
      var page = await ouvrir(nav, base, { taille: [1180, 820], memo: TOUT }), cdp = await page.context().newCDPSession(page);
      await cdp.send('Performance.enable'); await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
      try {
        if (s === 0) { await attendre(1200); await mesure(page, cdp, 'accueil', '.age[data-age="4"]'); await attendre(1500); await mesure(page, cdp, 'carte des missions', '#missions button[data-m="1"]'); }
        if (s === 1) {   // 4 ans, il neige : mission 2, troisième manche
          await entrer(page, '4', 1, 'perf'); await avancer(page, '4', 1, 2, 'perf'); await attendre(1200);
          var m = (await manche(page, '4', 1, 2)).m; await mesure(page, cdp, 'en jeu, 4 ans (il neige)', { opt: m.options.filter(function (z) { return z !== m.bon; })[0] });
        }
        if (s === 2) {   // 7 ans, le thermomètre puis l'orage
          await entrer(page, '7', 0, 'perf'); await attendre(1200); var m7 = (await manche(page, '7', 0, 0)).m; await mesure(page, cdp, 'en jeu, 7 ans (thermomètre)', { opt: m7.options.filter(function (z) { return z !== m7.bon; })[0] });
          await toucher(page, '#maison', 'perf'); await attendre(900); await ouvrirMission(page, '7', 7, 'perf'); await attendre(9000);
          var mo = (await manche(page, '7', 7, 0)).m; await mesure(page, cdp, 'en jeu, 7 ans (orage)', { opt: mo.options.filter(function (z) { return z !== mo.bon; })[0] });
        }
        if (s === 3) {   // la fête : dès l'arrivée des confettis
          await entrer(page, '4', 0, 'perf'); await avancer(page, '4', 0, 3, 'perf');
          var mf = (await manche(page, '4', 0, 3)).m; await toucher(page, { opt: mf.bon }, 'perf'); await jusqua(page, function (x) { return x.savoir; }, 8000); await attendre(1200);
          await toucher(page, '#continuer', 'perf'); await jusqua(page, function (x) { return x.ecran === 'bravo'; }, 8000, 20);
          await mesure(page, cdp, 'fête de fin de mission', '#versCarte');
        }
      } catch (err) { console.log('  (mesure interrompue : ' + err.message.split('\n')[0] + ')'); }
      page.erreurs.splice(0); await page.context().close();
    }
  }
  var lignes = [], sortie = {};
  console.log('\nFluidité, processeur ralenti 4 fois, 1180x820, médiane de ' + PASSES + ' passes (ms par image)');
  console.log('écran                              | img/s | script | style+mise en page | tâches | pire image | longues tâches (nb, max) | toucher→clic | toucher→image');
  Object.keys(res).forEach(function (nom) {
    var r = res[nom], f = function (k) { var v = r.map(function (x) { return x[k]; }).filter(function (x) { return x != null; }); return v.length ? mediane(v) : NaN; };
    var o = sortie[nom] = { ips: f('ips'), script: f('script'), style: f('style'), tache: f('tache'), pire: f('pire'), longues: f('longues'), longueMax: f('longueMax'), clic: f('clic'), reaction: f('reaction') };
    console.log((nom + '                                   ').slice(0, 34) + ' | ' + o.ips.toFixed(0) + '    | ' + o.script.toFixed(2) + '   | ' + o.style.toFixed(2) + '               | ' + o.tache.toFixed(2) + '   | ' + o.pire.toFixed(0) + ' ms      | ' + o.longues + ', ' + o.longueMax.toFixed(0) + ' ms              | ' + o.clic.toFixed(0) + ' ms       | ' + o.reaction.toFixed(0) + ' ms');
  });
  if (typeof fichier === 'string') fs.writeFileSync(fichier, JSON.stringify({ medianes: sortie, passes: res }, null, 1));
}

/* ───────── tout lancer ───────── */
(async function () {
  var serveur = null, base = typeof option('url') === 'string' ? option('url') : null;
  if (!base) { serveur = await servir(); base = 'http://127.0.0.1:' + serveur.address().port + '/jeu-meteo/'; }
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var nav = await chromium.launch(), debut = Date.now();
  try {
    if (!PERF_SEULE) {
      if (!option('scenes')) {
        console.log('Parcours complets (' + TAILLES.map(function (t) { return t.join('x'); }).join(', ') + '), une erreur exprès à chaque manche');
        var taches = [];
        var E = typeof option('etapes') === 'string' ? option('etapes').split(',').map(Number) : [0, 1, 2, 3, 4, 5], choix = option('etapes') || option('missions') || option('nouvelles');
        TAILLES.forEach(function (t) { E.forEach(function (e) { taches.push(function () { return parcours(nav, base, e, t); }); }); });
        // sans erreur aussi (trois étoiles) et en animations réduites, sur une tablette
        if (!choix) [2, 0].forEach(function (e) { taches.push(function () { return parcours(nav, base, e, TAILLES[0], { calme: true, erreurs: false }); }); });
        var enCours = [], LARGEUR = 3;     // trois parcours à la fois
        for (var i = 0; i < taches.length; i++) { (function (p) { enCours.push(p); p.then(function () { enCours.splice(enCours.indexOf(p), 1); }); })(taches[i]()); if (enCours.length >= LARGEUR) await Promise.race(enCours); }
        await Promise.all(enCours);
      }
      if (!option('sans-scenes')) { console.log('Bêtises d’enfant et pannes'); await scenes(nav, base); }
    }
    if (PERF) await fluidite(nav, base, PERF);
  } finally { await nav.close(); if (serveur) serveur.close(); }
  console.log('\n' + controles + ' contrôles en ' + Math.round((Date.now() - debut) / 1000) + ' s' + (CAPTURES && !PERF_SEULE ? ', captures dans ' + CAPTURES : ''));
  if (defauts.length) { console.log(defauts.length + ' défaut(s) :'); defauts.forEach(function (d) { console.log(' - ' + d); }); process.exit(1); }
  console.log('Aucun défaut.');
})().catch(function (e) { console.error(e); process.exit(2); });
