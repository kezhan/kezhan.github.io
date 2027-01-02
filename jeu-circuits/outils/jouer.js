// Joue vraiment au jeu, comme un enfant, dans Chromium (Playwright) : node jeu-circuits/outils/jouer.js
// Le script lance son propre petit serveur sur un port libre, puis :
//   - joue tous les défis des six étapes (--etapes=0,3 : seulement celles-là, 0 pour l'étoile), aux cinq tailles d'écran, au doigt (événements tactiles), en suivant les coups de pouce
//     après avoir fait des bêtises (touches au hasard, touches très rapides, doigt qui glisse, mauvais objets) ;
//   - à chaque écran : aucune erreur JavaScript, cibles tactiles d'au moins 44 px, rien qui déborde ni ne sort de l'écran ;
//   - rejoue les cas difficiles : mémoire interdite ou pleine, ../cartes/paquet.js absent, pas de synthèse vocale,
//     retour à l'accueil et rechargement en pleine mission, ancienne sauvegarde, deux doigts à la fois.
// Options : --perf (mesure la fluidité, processeur ralenti 4× puis 6×), --captures=DOSSIER (enregistre des PNG),
//           --url=http://… (teste un autre serveur, par exemple l'ancienne version), --vite (une seule taille : --taille=820x1180),
//           --cas-seuls ou --sans-cas (seulement, ou sans, les cas difficiles), --hasard (essaie aussi 150 touches au hasard par défi).
// Code de sortie 1 au moindre échec. Les données des défis, elles, sont vérifiées par verifier.js.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARGS = {};
process.argv.slice(2).forEach(function (a) { var m = /^--([^=]+)(?:=(.*))?$/.exec(a); if (m) ARGS[m[1]] = m[2] === undefined ? true : m[2]; });
var RACINE = path.resolve(__dirname, '..', '..');
var TAILLES = [[1180, 820], [1024, 768], [820, 1180], [390, 844], [844, 390]];
if (ARGS.vite) TAILLES = [(ARGS.taille || '1024x768').split('x').map(Number)];
var MIN = 44, echecs = [], nbVerifs = 0, base = '';

function echec(ou, quoi) { echecs.push(ou + ' : ' + quoi); console.log('  ✗ ' + ou + ' : ' + quoi); }
function attendre(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

/* ------------------------------------------------------------------ le serveur */
var TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml' };
function serveur() {
  return new Promise(function (ok) {
    var s = http.createServer(function (req, res) {
      var chemin = decodeURIComponent(req.url.split('?')[0]);
      if (chemin.slice(-1) === '/') chemin += 'index.html';
      var f = path.join(RACINE, chemin);
      if (f.indexOf(RACINE) !== 0) { res.writeHead(403); res.end(); return; }
      fs.readFile(f, function (err, data) {
        if (err) { res.writeHead(404); res.end('absent'); return; }
        res.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream', 'Cache-Control': 'no-store' });
        res.end(data);
      });
    });
    s.listen(0, '127.0.0.1', function () { ok(s); });
  });
}

/* ------------------------------------------------------------------ une page, ses erreurs, ses gestes */
async function ouvre(nav, w, h, opt) {
  opt = opt || {};
  var ctx = await nav.newContext({ viewport: { width: w, height: h }, deviceScaleFactor: 1, hasTouch: !opt.souris, isMobile: false, locale: 'fr-FR' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) erreurs.push('console.error : ' + m.text()); });
  // la police vient d'ailleurs : on ne dépend pas du réseau pour tester (le jeu retombe sur la police du système)
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  if (opt.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  if (opt.init) await page.addInitScript(opt.init);
  if (opt.memoire) await page.addInitScript(function (m) { try { if (!sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', '1'); for (var k in m) localStorage.setItem(k, m[k]); } } catch (x) { /* rien */ } }, opt.memoire);
  var cdp = await ctx.newCDPSession(page);
  var j = { ctx: ctx, page: page, erreurs: erreurs, cdp: cdp, w: w, h: h, souris: !!opt.souris, nom: opt.nom || (w + '×' + h) };
  await page.goto(base + '/jeu-circuits/index.html');
  await page.waitForSelector('#accueil .age');
  return j;
}
async function ferme(j, ou) {
  j.erreurs.forEach(function (e) { echec(ou || j.nom, e); });
  await j.ctx.close();
}
async function doigt(j, type, x, y) {
  await j.cdp.send('Input.dispatchTouchEvent', { type: type, touchPoints: type === 'touchEnd' || type === 'touchCancel' ? [] : [{ x: Math.round(x), y: Math.round(y), id: 1 }] });
}
async function tape(j, x, y) {
  if (j.souris) { await j.page.mouse.click(x, y); return; }
  await j.page.touchscreen.tap(x, y);
}
async function glisse(j, a, b, opt) {
  opt = opt || {};
  var n = opt.pas || 12, k;      // un glissé vif, en beaucoup de petits pas : c'est lui qui faisait perdre l'appui suivant
  if (j.souris) {
    await j.page.mouse.move(a[0], a[1]); await j.page.mouse.down();
    for (k = 1; k <= n; k++) await j.page.mouse.move(a[0] + (b[0] - a[0]) * k / n, a[1] + (b[1] - a[1]) * k / n);
    await j.page.mouse.up(); return;
  }
  await doigt(j, 'touchStart', a[0], a[1]);
  for (k = 1; k <= n; k++) await doigt(j, 'touchMove', a[0] + (b[0] - a[0]) * k / n, a[1] + (b[1] - a[1]) * k / n);
  await doigt(j, opt.annule ? 'touchCancel' : 'touchEnd');
}
function milieu(j, sel) {
  return j.page.evaluate(function (s) {
    var el = document.querySelector(s); if (!el) return null;
    var r = el.getBoundingClientRect(); return r.width ? [r.left + r.width / 2, r.top + r.height / 2] : null;
  }, sel);
}
async function tapeSur(j, sel) {
  var m = await milieu(j, sel);
  if (!m) throw new Error('introuvable ou invisible : ' + sel);
  await tape(j, m[0], m[1]);
}
function caseSel(i) { return '#plateau .case[data-i="' + i + '"] .touche'; }

/* ------------------------------------------------------------------ ce qu'on vérifie sur chaque écran */
async function controle(j, ou) {
  nbVerifs++;
  var soucis = await j.page.evaluate(function (MIN) {
    var l = [], W = innerWidth, H = innerHeight;
    function visible(el) {
      if (!el.getClientRects().length) return false;
      var s = getComputedStyle(el); if (s.visibility === 'hidden' || s.display === 'none') return false;
      for (var p = el; p; p = p.parentElement) if (p.hidden) return false;
      return true;
    }
    function nom(el) { return (el.id ? '#' + el.id : el.tagName.toLowerCase() + (el.className && el.className.baseVal === undefined && el.className ? '.' + String(el.className).split(' ')[0] : '')) + (el.getAttribute('data-n') ? '[' + el.getAttribute('data-n') + ']' : '') + (el.getAttribute('data-i') ? '[' + el.getAttribute('data-i') + ']' : ''); }
    // un voile plein écran (carte de la prise, écran final) cache le reste : on ne mesure que ce qui est dessus
    var voile = [].filter.call(document.querySelectorAll('.voile'), visible)[0];
    function concerne(el) { return !voile || voile.contains(el) || el.closest('#barre'); }
    // 1. cibles tactiles
    var cibles = [].slice.call(document.querySelectorAll('button, a[href], #paquet'));
    [].forEach.call(document.querySelectorAll('#plateau .case'), function (c) {
      if (c.classList.contains('tourne') || c.classList.contains('t-inter') || c.classList.contains('pose') || c.classList.contains('fente')) cibles.push(c.querySelector('.touche'));
    });
    cibles.forEach(function (el) {
      if (!el || !visible(el) || !concerne(el)) return;
      var r = el.getBoundingClientRect();
      if (r.width < MIN - 0.5 || r.height < MIN - 0.5) l.push('cible trop petite ' + nom(el.closest('.case') || el) + ' ' + Math.round(r.width) + '×' + Math.round(r.height));
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) {
        // l'accueil et les cartes peuvent défiler sur un tout petit écran : ce n'est pas « hors écran »
        var d = el.closest('#accueil, .voile');
        if (!d || d.scrollHeight <= d.clientHeight + 1) l.push('hors écran ' + nom(el) + ' ' + [Math.round(r.left), Math.round(r.top), Math.round(r.right), Math.round(r.bottom)].join(','));
      }
    });
    // 2. débordements
    var de = document.documentElement;
    if (de.scrollWidth > de.clientWidth + 1) l.push('la page déborde en largeur (' + de.scrollWidth + ' > ' + de.clientWidth + ')');
    if (de.scrollHeight > de.clientHeight + 1) l.push('la page déborde en hauteur (' + de.scrollHeight + ' > ' + de.clientHeight + ')');
    [].forEach.call(document.querySelectorAll('#fiche, #fiche .txt, #titre, #consigne, #num, #bas, #bandeau, #bandeau p, #bandeau button, .carte, .carte p, .carte h2, .choix button, .choix a, #compris, .age, .age .quoi, #libre, h1, .histoire, #tiroir, .piece, .boite, .boite b, .obj span, #objectif'), function (el) {
      if (!visible(el) || !concerne(el)) return;
      if (el.scrollWidth > el.clientWidth + 2) l.push('texte ou contenu qui déborde en largeur dans ' + nom(el) + ' (' + el.scrollWidth + ' > ' + el.clientWidth + ')');
      // (pas les titres ni le tiroir : leurs lettres et leurs pièces choisies dépassent exprès de quelques points)
      if (el.scrollHeight > el.clientHeight + 2 && /^(fiche|bandeau|compris|libre)$|^BUTTON$|^A$/.test(el.id || el.tagName) && !el.closest('#tiroir')) l.push('contenu qui déborde en hauteur dans ' + nom(el) + ' (' + el.scrollHeight + ' > ' + el.clientHeight + ')');
    });
    // 3. les blocs importants restent dans l'écran, et dans leur parent
    [].forEach.call(document.querySelectorAll('#fiche, #zone, #plateau, #bas, #bandeau, #bandeau > *, .boite, .obj, #banc, #tiroir .piece, #objectif, .carte, #guirlande .lampion, #barre > *'), function (el) {
      if (!visible(el) || !concerne(el)) return;
      var r = el.getBoundingClientRect(), d = el.closest('.voile');
      if (d && d.scrollHeight > d.clientHeight + 1) return;
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) l.push('hors écran ' + nom(el) + ' ' + [Math.round(r.left), Math.round(r.top), Math.round(r.right), Math.round(r.bottom)].join(','));
    });
    var bd = document.querySelector('#bandeau');
    if (bd && visible(bd)) {
      var rb = bd.getBoundingClientRect();
      [].forEach.call(bd.children, function (el) { if (!visible(el)) return; var r = el.getBoundingClientRect(); if (r.top < rb.top - 1 || r.bottom > rb.bottom + 1 || r.left < rb.left - 1 || r.right > rb.right + 1) l.push('sort du bandeau : ' + nom(el)); });
    }
    // 4. chevauchements : la barre, la guirlande et la fiche ne se marchent pas dessus
    function croise(a, b) { var x = a.getBoundingClientRect(), y = b.getBoundingClientRect(); return x.left < y.right - 1 && y.left < x.right - 1 && x.top < y.bottom - 1 && y.top < x.bottom - 1; }
    var barre = [].filter.call(document.querySelectorAll('#barre > *'), visible), autres = [].filter.call(document.querySelectorAll('#guirlande .lampion, .marche, #fiche, #jeu, .carte, .age, #libre, h1'), function (el) { return visible(el); });
    barre.forEach(function (a) { autres.forEach(function (b) { if (croise(a, b)) { var d = b.closest('#accueil, .voile'); if (!d || d.scrollHeight <= d.clientHeight + 1) l.push(nom(a) + ' chevauche ' + nom(b)); } }); });
    var lamp = [].filter.call(document.querySelectorAll('#guirlande .lampion, .marche'), visible), fiche = document.querySelector('#jeu');
    if (fiche && visible(fiche)) lamp.forEach(function (a) { var x = a.getBoundingClientRect(), y = fiche.getBoundingClientRect(); if (x.bottom > y.top + 6 && x.right > y.left + 1) l.push(nom(a) + ' chevauche le plan de travail'); });
    // 5. le plateau n'est pas minuscule
    var pl = document.querySelector('#plateau');
    if (pl && visible(pl)) { var c = pl.querySelector('.case .touche'); if (c && c.getBoundingClientRect().width < MIN) l.push('cases du plateau trop petites : ' + Math.round(c.getBoundingClientRect().width) + ' px'); }
    return l;
  }, MIN);
  soucis.forEach(function (s) { echec(ou, s); });
}
var vues = {};
async function capture(j, nom) {
  if (!ARGS.captures) return;
  var f = path.join(ARGS.captures, j.w + 'x' + j.h + '-' + nom + '.png');
  if (vues[f]) return; vues[f] = 1;
  fs.mkdirSync(ARGS.captures, { recursive: true });
  await j.page.screenshot({ path: f });
}

/* ------------------------------------------------------------------ jouer */
function etat(j) {
  return j.page.evaluate(function () {
    var bd = document.querySelector('#bandeau');
    return { ecran: document.body.getAttribute('data-ecran'), tri: document.body.getAttribute('data-geste') === 'tri', bandeau: bd && !bd.hidden ? (bd.querySelector('#suite') ? 'suite' : bd.querySelector('.rep') ? 'question' : bd.querySelector('#revisse') ? 'revisse' : 'attente') : '',
      titre: (document.querySelector('#titre') || {}).textContent, consigne: (document.querySelector('#consigne') || {}).textContent,
      texte: bd && !bd.hidden ? bd.textContent : '' };
  });
}
// les bêtises d'un enfant : touches partout, touches très rapides, pièce lâchée n'importe où, geste interrompu
async function betises(j, graine) {
  var infos = await j.page.evaluate(function () {
    function m(el) { var r = el.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }
    return { cases: [].map.call(document.querySelectorAll('#plateau .case .touche'), m), pieces: [].map.call(document.querySelectorAll('#tiroir .piece:not(.partie)'), m) };
  });
  var g = graine || 1, k;
  function alea(n) { g = (g * 16807) % 2147483647; return g % n; }
  for (k = 0; k < 6; k++) { var c = infos.cases[alea(infos.cases.length)]; await tape(j, c[0], c[1]); }
  var c0 = infos.cases[alea(infos.cases.length)];
  for (k = 0; k < 7; k++) await tape(j, c0[0], c0[1]);                       // la même case, très vite
  if (infos.pieces.length) {
    var p = infos.pieces[alea(infos.pieces.length)], q = infos.cases[alea(infos.cases.length)];
    await glisse(j, p, q);                                                    // une pièce lâchée sur une case au hasard
    await glisse(j, infos.pieces[0], [j.w - 3, 3]);                           // lâchée hors du plan
    await glisse(j, infos.pieces[0], infos.cases[0], { annule: true });       // geste interrompu par le système
  }
  await glisse(j, infos.cases[alea(infos.cases.length)], infos.cases[alea(infos.cases.length)]);   // le doigt glisse d'une case à l'autre
  await souffle(j);
}
// le jeu demande une pause à qui tape partout (« Doucement ! ») : on l'attend, comme un enfant qui écoute
async function souffle(j) {
  await j.page.waitForFunction(function () { return !document.querySelector('#plateau').classList.contains('repos'); }, null, { timeout: 4000 }).catch(function () {});
}
// suit les coups de pouce jusqu'à la réussite ; rend le nombre de gestes
// les objets à ranger : une erreur exprès, puis on suit « data-juste », une fois en glissant, une fois en touchant
async function trie(j, ou) {
  var n = 0, banc = await j.page.evaluate(function () { return !!document.querySelector('#banc'); });
  for (; n < 12; n++) {
    var o = await j.page.evaluate(function () { var b = document.querySelector('.obj:not(.partie)'); return b && { n: b.dataset.n, b: b.dataset.juste, faux: [].filter.call(document.querySelectorAll('.boite'), function (x) { return x.dataset.b !== b.dataset.juste; })[0].dataset.b }; });
    if (!o) return n;
    var a = await milieu(j, '.obj[data-n="' + o.n + '"]'), c = await milieu(j, '.boite[data-b="' + o.b + '"]');
    if (banc) {
      if (!n) { await glisse(j, a, c); if (!/pinces/.test((await etat(j)).consigne) && !ARGS.en) echec(ou, 'un objet se range sans essai'); }
      if (n % 2) await glisse(j, a, await milieu(j, '#banc')); else await tape(j, a[0], a[1]);
      var on = await j.page.evaluate(function () { return document.querySelector('#banc').classList.contains('on'); }); if (on !== (o.b === 'oui')) echec(ou, 'le banc ne dit pas la vérité');
      if (!n) { await controle(j, ou + ' (banc)'); await capture(j, 'banc'); }
    }
    if (!n) { await glisse(j, a, await milieu(j, '.boite[data-b="' + o.faux + '"]')); if (await j.page.evaluate(function (n) { return document.querySelector('.obj[data-n="' + n + '"]').classList.contains('partie'); }, o.n)) echec(ou, 'la mauvaise boîte est acceptée'); await attendre(120); await capture(j, 'tri-erreur'); }
    if (n % 2) await glisse(j, a, c); else { await tape(j, a[0], a[1]); await tape(j, c[0], c[1]); }
  }
  echec(ou, 'rangement sans fin'); return n;
}
async function resout(j, ou) {
  var gestes = 0, e, bloque = 0;
  for (;;) {
    e = await etat(j);
    if (e.bandeau || e.ecran !== 'jeu') return gestes;
    if (e.tri) { if (gestes) { await attendre(150); if (++bloque > 40) { echec(ou, 'rangement non reconnu'); return gestes; } } else gestes = await trie(j, ou); continue; }
    if (/essayons toutes les positions/.test(e.consigne)) { await attendre(200); continue; }      // le jeu montre que la règle est bonne
    if (gestes > 80) { echec(ou, 'pas résolu après 80 gestes guidés'); return gestes; }
    await souffle(j);
    await j.page.evaluate(function () { document.querySelector('#coup-de-pouce').click(); });
    var aide = await j.page.evaluate(function () {
      var a = document.querySelector('#aides .anneau'); if (!a) return null;
      var w = +getComputedStyle(document.querySelector('#plateau')).getPropertyValue('--w');
      var i = (+a.getAttribute('cy') - 50) / 100 * w + (+a.getAttribute('cx') - 50) / 100;
      return { i: i, tape: !!document.querySelector('#aides .doigt'), pieces: [].map.call(document.querySelectorAll('#tiroir .piece.clin'), function (b) { return b.getAttribute('data-n'); }),
        posees: [].map.call(document.querySelectorAll('#plateau .case.pose'), function (c) { return +c.getAttribute('data-i'); }) };
    });
    if (!aide) {
      // la réussite arrive un instant après le dernier geste
      await attendre(120);
      if (++bloque > 25) { echec(ou, 'aucune aide proposée et défi non réussi'); return gestes; }
      continue;
    }
    bloque = 0; gestes++;
    var cible = await milieu(j, caseSel(aide.i));
    if (aide.tape) await tape(j, cible[0], cible[1]);
    else if (aide.pieces.length) {
      var dep = await milieu(j, '#tiroir .piece[data-n="' + aide.pieces[0] + '"]');
      if (gestes % 2) await glisse(j, dep, cible); else { await tape(j, dep[0], dep[1]); await tape(j, cible[0], cible[1]); }
    } else {
      // la bonne pièce est posée ailleurs : on range tout ce qui est posé
      for (var k = 0; k < aide.posees.length; k++) { var m = await milieu(j, caseSel(aide.posees[k])); await glisse(j, m, [j.w - 3, 3]); }
    }
  }
}
// age : '4' ou '7' (les deux portes), 'libre', ou 'e0' à 'e5' (une étape)
async function entre(j, age) {
  await tapeSur(j, age === 'libre' ? '#libre' : '.age[data-age="' + (age === '4' || age === 'e0' || age === 'e1' ? 4 : 7) + '"]');
  if (await j.page.evaluate(function () { return !document.querySelector('#prise').hidden; })) {
    await controle(j, j.nom + ' prise'); await capture(j, 'prise');
    await tapeSur(j, '#compris');
  }
  await j.page.waitForSelector('#jeu:not([hidden])');
  if (age.charAt(0) === 'e') { await attendre(60); await tapeSur(j, '.marche[data-m="' + age.charAt(1) + '"]'); await attendre(60); }
}
// une étape entière, du défi 1 à l'écran final
async function partieEntiere(j, age, opt) {
  opt = opt || {};
  var n, e, ou;
  await entre(j, age); age = await j.page.evaluate(function () { return 'e' + document.querySelector('.marche.ici').dataset.m; });
  var combien = await j.page.evaluate(function () { return document.querySelectorAll('.lampion').length; });
  for (n = 0; n < combien; n++) {
    ou = j.nom + ' ' + age + ' défi ' + (n + 1);
    e = await etat(j);
    if (e.ecran !== 'jeu' || e.bandeau) { echec(ou, 'écran inattendu au départ (' + e.ecran + ', ' + e.bandeau + ')'); return false; }
    var num = await j.page.evaluate(function () { return document.querySelector('#num').textContent; });
    if (num.indexOf(String(n + 1)) < 0) echec(ou, 'numéro affiché « ' + num + ' »');
    await controle(j, ou + ' (départ)'); await capture(j, age + '-' + (n + 1) + '-a-depart');
    if (opt.aide && !e.tri) { await j.page.evaluate(function () { document.querySelector('#coup-de-pouce').click(); }); await attendre(150); await capture(j, age + '-' + (n + 1) + '-b-aide'); }
    if (!opt.sage && !e.tri) await betises(j, n * 7 + (age === 'e0' ? 3 : 11) + j.w);
    await controle(j, ou + ' (en jeu)');
    await resout(j, ou);
    await j.page.waitForFunction(function () { var b = document.querySelector('#bandeau'); return !b.hidden && (b.querySelector('#suite') || b.querySelector('.rep')); }, null, { timeout: 12000 }).catch(function () {});
    e = await etat(j);
    if (e.bandeau === 'question') {
      await attendre(500); await controle(j, ou + ' (question)'); await capture(j, age + '-' + (n + 1) + '-c-question');
      await tapeSur(j, '#bandeau .rep[data-rep="' + (n % 2) + '"]');
      await j.page.waitForSelector('#revisse', { timeout: 5000 });
      await attendre(500); await controle(j, ou + ' (explication)'); await capture(j, age + '-' + (n + 1) + '-d-explication');
      await tapeSur(j, '#revisse');
      await j.page.waitForSelector('#suite', { timeout: 5000 });
      e = await etat(j);
    }
    if (e.bandeau !== 'suite') { echec(ou, 'pas de réussite (bandeau « ' + e.bandeau + ' »)'); return false; }
    await attendre(500);
    await controle(j, ou + ' (bravo)'); await capture(j, age + '-' + (n + 1) + '-e-bravo');
    if (!(await j.page.evaluate(function (n) { return document.querySelector('.lampion[data-n="' + n + '"]').classList.contains('on'); }, n))) echec(ou, 'lampion éteint après la réussite');
    await tapeSur(j, '#suite');
    await attendre(60);
  }
  e = await etat(j);
  if (e.ecran !== 'final') { echec(j.nom + ' ' + age, 'pas d’écran final après le dernier défi'); return false; }
  if (!opt.sansMemoire) { var sus = await j.page.evaluate(function () { var m = JSON.parse(localStorage.getItem('circuits-atelier')), l = Defis.ETAPES[+document.querySelector('.marche.ici').dataset.m].l; return l.filter(function (x) { return !(x[1] < m.fait[x[0]] || m.hors[x[0]].indexOf(x[1]) >= 0); }).length; }); if (sus) echec(j.nom + ' ' + age, sus + ' défi(s) non enregistré(s)'); }
  await attendre(600);
  await controle(j, j.nom + ' ' + age + ' ans final'); await capture(j, age + '-final');
  return true;
}

/* ------------------------------------------------------------------ les scénarios */
async function tourComplet(nav, t) {
  var nom = t[0] + '×' + t[1];
  console.log('— ' + nom + ' : les séries en entier, au doigt —');
  for (var a = 0; a < 6; a++) {
    var age = 'e' + a; if (ARGS.etapes && String(ARGS.etapes).split(',').indexOf(String(a)) < 0) continue;
    var j = await ouvre(nav, t[0], t[1], { nom: nom });
    if (!a) { await controle(j, nom + ' accueil'); await capture(j, 'accueil'); }
    var ok = await partieEntiere(j, age, { aide: !!ARGS.captures });
    if (ok && !a) {
      // l'atelier libre depuis l'écran final, puis retour à l'accueil
      await tapeSur(j, '#vers-libre'); await attendre(300);
      await controle(j, nom + ' atelier libre'); await capture(j, 'libre');
      await betises(j, 5); await betises(j, 9);
      await controle(j, nom + ' atelier libre (après jeu)'); await capture(j, 'libre-apres');
      await tapeSur(j, '#maison'); await attendre(100);
      if ((await etat(j)).ecran !== 'accueil') echec(nom, 'la maison ne ramène pas à l’accueil');
    }
    console.log('  ' + (ok ? '✓' : '✗') + ' étape ' + (a || '★') + ' : tous les défis' + (ok ? ' réussis, écran final atteint' : ''));
    await ferme(j, nom + ' ' + age + ' ans');
  }
}
async function scenario(nom, f) {
  var avant = echecs.length;
  try { await f(); } catch (x) { echec(nom, 'exception du script : ' + (x && x.message)); }
  console.log('  ' + (echecs.length === avant ? '✓' : '✗') + ' ' + nom);
}
function cle(j) { return j.page.evaluate(function () { try { return localStorage.getItem('circuits-atelier'); } catch (x) { return 'interdit'; } }); }

async function casDifficiles(nav) {
  console.log('— cas difficiles (1024×768) —');
  var W = 1024, H = 768, j, e;

  await scenario('mémoire interdite (localStorage lève à chaque accès) : partie entière à 4 ans', async function () {
    j = await ouvre(nav, W, H, { nom: 'mémoire interdite', init: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } });
    await partieEntiere(j, 'e0', { sansMemoire: true, sage: true });
    await ferme(j);
  });
  await scenario('mémoire pleine (setItem lève) : partie entière à 7 ans', async function () {
    j = await ouvre(nav, W, H, { nom: 'mémoire pleine', init: function () { Storage.prototype.setItem = function () { throw new Error('plein'); }; } });
    await partieEntiere(j, 'e2', { sansMemoire: true, sage: true });
    await ferme(j);
  });
  await scenario('../cartes/paquet.js absent : écran final sans paquet, sans erreur', async function () {
    j = await ouvre(nav, W, H, { nom: 'sans paquet', sansPaquet: true, memoire: { 'circuits-atelier': JSON.stringify({ muet: false, prise: true, fait: { '4': 5, '7': 0 }, hors: { '4': [11, 12] } }) } });
    await entre(j, '4'); await resout(j, 'sans paquet'); await j.page.waitForSelector('#suite'); await tapeSur(j, '#suite'); await attendre(300);
    e = await etat(j); if (e.ecran !== 'final') echec('sans paquet', 'pas d’écran final');
    if (await j.page.evaluate(function () { return !document.querySelector('#paquet').hidden; })) echec('sans paquet', 'le paquet est annoncé alors qu’il n’existe pas');
    await controle(j, 'sans paquet final');
    await ferme(j);
  });
  await scenario('avec paquet.js : Paquet.donner(âge, « circuits-etape-n-date ») une seule fois par jour', async function () {
    j = await ouvre(nav, W, H, { nom: 'paquet', memoire: { 'circuits-atelier': JSON.stringify({ muet: true, prise: true, fait: { '4': 0, '7': 4 }, hors: { '7': [10, 12] } }) },
      init: function () { window.__dons = []; document.addEventListener('DOMContentLoaded', function () { if (!window.Paquet) return; var d = Paquet.donner; Paquet.donner = function (a, r) { window.__dons.push([a, r]); return d.apply(Paquet, arguments); }; }); } });
    await entre(j, '7'); await resout(j, 'paquet'); await j.page.waitForSelector('#suite'); await tapeSur(j, '#suite'); await attendre(300);
    var dons = await j.page.evaluate(function () { return window.__dons; }), lien = await j.page.evaluate(function () { var a = document.querySelector('#paquet'); return a.hidden ? '' : a.getAttribute('href'); });
    if (dons.length !== 1 || dons[0][0] !== '7' || !/^circuits-etape-2-\d{4}-\d\d-\d\d$/.test(dons[0][1])) echec('paquet', 'appel inattendu : ' + JSON.stringify(dons));
    if (!/cartes\/index\.html\?age=7$/.test(lien)) echec('paquet', 'lien du paquet : « ' + lien + ' »');
    await controle(j, 'paquet final'); await capture(j, '7-final-paquet');
    var retour = await j.page.evaluate(function () { return [document.querySelector('#retour').getAttribute('href'), document.querySelector('.choix a').getAttribute('href')]; });
    if (retour[0] !== '../jeux/' || retour[1] !== '../jeux/') echec('paquet', 'lien retour modifié : ' + retour);
    // on rejoue le dernier défi le même jour : pas de second paquet
    await tapeSur(j, '#changer'); await entre(j, '7');
    await j.page.evaluate(function () { document.querySelector('.lampion[data-n="6"]').click(); });
    await resout(j, 'paquet (2)'); await j.page.waitForSelector('#suite'); await tapeSur(j, '#suite'); await attendre(300);
    if (await j.page.evaluate(function () { return !document.querySelector('#paquet').hidden; })) echec('paquet', 'un second paquet le même jour');
    await ferme(j);
  });
  await scenario('pas de synthèse vocale (speechSynthesis supprimé) : partie entière à 4 ans', async function () {
    j = await ouvre(nav, W, H, { nom: 'sans voix', init: function () { try { delete window.speechSynthesis; } catch (x) { /* rien */ } Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); delete window.SpeechSynthesisUtterance; } });
    if (await j.page.evaluate(function () { return !!window.speechSynthesis; })) echec('sans voix', 'speechSynthesis est encore là : le test ne prouve rien');
    await partieEntiere(j, '4', { sage: true });
    await tapeSur(j, '#rejouer'); await attendre(200); await tapeSur(j, '#redire'); await tapeSur(j, '#son'); await tapeSur(j, '#son');
    await ferme(j);
  });
  await scenario('une voix française existe : la consigne est dite à 4 ans, redite par le bouton, et coupée par le son', async function () {
    j = await ouvre(nav, W, H, { nom: 'voix', init: function () {
      window.__dit = [];
      var faux = { getVoices: function () { return [{ lang: 'fr-FR', localService: true, name: 'essai' }]; }, cancel: function () {}, speak: function (u) { window.__dit.push(u.text); }, addEventListener: function () {} };
      Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true });
      window.SpeechSynthesisUtterance = function (t) { this.text = t; };
    } });
    await entre(j, '4');
    var dit = await j.page.evaluate(function () { return window.__dit; }), consigne = (await etat(j)).consigne.replace(/[\u00a0\u202f]/g, ' ').replace(/’/g, "'");
    if (!dit.length) echec('voix', 'rien n’est dit à l’arrivée');
    if (!/pile.*eau.*adulte.*prises.*bouton vert/.test(dit[0])) echec('voix', 'la carte de sécurité n’est pas dite en entier : « ' + dit[0] + ' »');
    else if (dit[dit.length - 1].replace(/[\u00a0\u202f]/g, ' ') !== consigne) echec('voix', 'la voix dit « ' + dit[dit.length - 1] + ' » et l’écran « ' + consigne + ' »');
    var n = dit.length;
    await tapeSur(j, '#redire');
    if ((await j.page.evaluate(function () { return window.__dit.length; })) !== n + 1) echec('voix', 'le bouton « écouter » ne redit pas la consigne');
    await resout(j, 'voix'); await j.page.waitForSelector('#suite'); await attendre(200);
    dit = await j.page.evaluate(function () { return window.__dit; });
    if (!/Bravo/.test(dit[dit.length - 1])) echec('voix', 'le bravo n’est pas dit : « ' + dit[dit.length - 1] + ' »');
    n = dit.length; await tapeSur(j, '#redire'); await attendre(50); dit = await j.page.evaluate(function () { return window.__dit; });
    if (dit.length !== n + 1 || !/^Bravo.*bouton vert/.test(dit[n])) echec('voix', 'le bravo ne se réécoute pas : « ' + dit[dit.length - 1] + ' »');
    await tapeSur(j, '#son'); n = dit.length; await tapeSur(j, '#suite'); await attendre(200);
    if ((await j.page.evaluate(function () { return window.__dit.length; })) !== n) echec('voix', 'la voix parle alors que le son est coupé');
    await ferme(j);
  });
  await scenario('retour à l’accueil en pleine mission, puis reprise au même défi', async function () {
    j = await ouvre(nav, W, H, { nom: 'accueil en mission', memoire: { 'circuits-atelier': JSON.stringify({ muet: false, prise: true, fait: { '4': 3, '7': 0 }, hors: { '4': [11] } }) } });
    await entre(j, '4'); await betises(j, 4);
    var c = await milieu(j, '#tiroir .piece:not(.partie)');
    if (c) await tape(j, c[0], c[1]);                         // une pièce choisie, pas encore posée
    await tapeSur(j, '#maison'); await attendre(100);
    e = await etat(j); if (e.ecran !== 'accueil') echec('accueil en mission', 'écran ' + e.ecran);
    await controle(j, 'accueil en mission');
    await attendre(1500);                                     // les minuteries de l'ancienne partie ne doivent rien casser
    await entre(j, '4');
    var num = await j.page.evaluate(function () { return document.querySelector('#num').textContent; });
    if (num !== '5') echec('accueil en mission', 'reprise au défi ' + num + ' au lieu de 5');
    await resout(j, 'accueil en mission'); await j.page.waitForSelector('#suite');
    await tapeSur(j, '#maison'); await attendre(2500);        // accueil pendant la fête
    await ferme(j);
  });
  await scenario('rechargement de la page en pleine mission : la progression est gardée, le défi repart proprement', async function () {
    j = await ouvre(nav, W, H, { nom: 'rechargement' });
    await entre(j, '7'); await resout(j, 'rechargement'); await j.page.waitForSelector('#suite'); await tapeSur(j, '#suite');
    await betises(j, 2);
    await j.page.reload(); await j.page.waitForSelector('#accueil .age');
    var m = JSON.parse(await cle(j));
    if (m.fait['7'] !== 1 || m.prise !== true) echec('rechargement', 'mémoire après rechargement : ' + JSON.stringify(m));
    await tapeSur(j, '.age[data-age="7"]'); await j.page.waitForSelector('#jeu:not([hidden])');
    if (await j.page.evaluate(function () { return !document.querySelector('#prise').hidden; })) echec('rechargement', 'la carte de la prise revient');
    var num = await j.page.evaluate(function () { return document.querySelector('#num').textContent; });
    if (!/2\/7/.test(num)) echec('rechargement', 'reprise à « ' + num + ' »');
    await resout(j, 'rechargement (2)'); await j.page.waitForSelector('#suite');
    await ferme(j);
  });
  await scenario('anciennes sauvegardes : même clé « circuits-atelier », même format, valeurs abîmées tolérées', async function () {
    var cas = [
      [JSON.stringify({ muet: true, prise: true, fait: { '4': 10, '7': 6 } }), '7', 'Défi 3/7', true],
      [JSON.stringify({ muet: false, prise: true, fait: { '4': 10, '7': 6 } }), '4', '4', false],
      [JSON.stringify({ prise: true, fait: { '4': 2.6, '7': 99 } }), '4', '3', false],
      [JSON.stringify({ prise: true, fait: { '4': -4, '7': 'abc' } }), '4', '1', false],
      [JSON.stringify({ prise: true, fait: null }), '7', 'Défi 1/7', false],
      ['{pas du json', '7', 'Défi 1/7', false],
      ['null', '4', '1', false]
    ];
    for (var k = 0; k < cas.length; k++) {
      j = await ouvre(nav, W, H, { nom: 'sauvegarde ' + (k + 1), memoire: { 'circuits-atelier': cas[k][0] } });
      await entre(j, cas[k][1]);
      var num = await j.page.evaluate(function () { return document.querySelector('#num').textContent; });
      if (num !== cas[k][2]) echec('sauvegarde ' + cas[k][0], 'arrive à « ' + num + ' » au lieu de « ' + cas[k][2] + ' »');
      var muet = await j.page.evaluate(function () { return document.querySelector('#son').getAttribute('aria-pressed') === 'true'; });
      if (muet !== cas[k][3]) echec('sauvegarde ' + cas[k][0], 'réglage du son perdu');
      if (k === 0) {
        var ouverts = await j.page.evaluate(function () { return [].filter.call(document.querySelectorAll('.lampion'), function (b) { return !b.disabled; }).length; });
        if (ouverts !== 7) echec('sauvegarde', ouverts + ' lampions ouverts au lieu de 7');
        await resout(j, 'sauvegarde'); await j.page.waitForSelector('#suite');
        var m = JSON.parse(await cle(j));
        if (m.fait['7'] !== 6 || m.hors['7'].join() !== '10' || m.fait['4'] !== 10 || m.muet !== true || m.prise !== true || Object.keys(m).sort().join() !== 'fait,hors,muet,prise') echec('sauvegarde', 'format après une réussite : ' + JSON.stringify(m));
      }
      await ferme(j);
    }
  });
  await scenario('deux doigts : accueil, « recommencer » ou autre défi pendant qu’une pièce est tenue', async function () {
    j = await ouvre(nav, W, H, { nom: 'deux doigts', memoire: { 'circuits-atelier': JSON.stringify({ muet: false, prise: true, fait: { '4': 9, '7': 9 }, hors: { '7': [10] } }) } });
    var boutons = ['#refaire', '.lampion[data-n="3"]', '#maison'];
    for (var k = 0; k < boutons.length; k++) {
      if ((await etat(j)).ecran === 'accueil') await entre(j, '7');
      var p = await milieu(j, '#tiroir .piece:not(.partie)'), c = await milieu(j, caseSel(0));
      await doigt(j, 'touchStart', p[0], p[1]); await doigt(j, 'touchMove', p[0], p[1] - 40); await doigt(j, 'touchMove', c[0], c[1]);
      await j.page.evaluate(function (s) { document.querySelector(s).click(); }, boutons[k]);     // l'autre main
      await doigt(j, 'touchMove', c[0] + 30, c[1] + 10); await doigt(j, 'touchEnd');
      await attendre(100);
      if (await j.page.evaluate(function () { return !!document.querySelector('#fantome'); })) echec('deux doigts', 'la pièce fantôme reste à l’écran après ' + boutons[k]);
      // et un simple appui commencé avant, relâché après
      if ((await etat(j)).ecran === 'accueil') await entre(j, '7');
      c = await milieu(j, caseSel(1));
      await doigt(j, 'touchStart', c[0], c[1]);
      await j.page.evaluate(function (s) { document.querySelector(s).click(); }, boutons[k]);
      await doigt(j, 'touchEnd'); await attendre(60);
    }
    if ((await etat(j)).ecran === 'accueil') await entre(j, '7');
    await resout(j, 'deux doigts'); await j.page.waitForSelector('#suite');
    await ferme(j);
  });
  await scenario('à la souris et au clavier : défi posé par Entrée, Échap annule le choix', async function () {
    j = await ouvre(nav, W, H, { nom: 'souris', souris: true, memoire: { 'circuits-atelier': JSON.stringify({ muet: false, prise: true, fait: { '4': 2, '7': 0 } }) } });
    await entre(j, '4');
    await j.page.focus('#tiroir .piece'); await j.page.keyboard.press('Enter');
    if (!(await j.page.evaluate(function () { return document.querySelector('#tiroir .piece').classList.contains('choisie'); }))) echec('souris', 'Entrée ne choisit pas la pièce');
    await j.page.keyboard.press('Escape');
    if (await j.page.evaluate(function () { return document.querySelector('#tiroir .piece').classList.contains('choisie'); })) echec('souris', 'Échap n’annule pas');
    await resout(j, 'souris'); await j.page.waitForSelector('#suite');
    await j.page.focus('#suite'); await j.page.keyboard.press('Enter'); await attendre(100);
    if ((await j.page.evaluate(function () { return document.querySelector('#num').textContent; })) !== '4') echec('souris', 'Entrée sur « Défi suivant » ne passe pas au défi 4');
    await ferme(j);
  });
  await scenario('les défis changent d’une partie à l’autre (sens du plan, fils de départ, ordre du tiroir) et restent solubles', async function () {
    var vus = {}, n = 0;
    for (var k = 0; k < 6; k++) {
      j = await ouvre(nav, W, H, { nom: 'variété ' + k, memoire: { 'circuits-atelier': JSON.stringify({ muet: true, prise: true, fait: { '4': 0, '7': 9 }, hors: { '7': [10] } }) } });
      await entre(j, '7');
      var s = await j.page.evaluate(function () {
        return [].map.call(document.querySelectorAll('#plateau .case'), function (c) { var r = c.querySelector('.rot'); return c.getAttribute('class').replace(/case|arrive/g, '').trim() + (r ? r.style.transform : ''); }).join('|') +
          ' // ' + [].map.call(document.querySelectorAll('#tiroir .piece'), function (b) { return b.getAttribute('aria-label'); }).join(',');
      });
      if (!vus[s]) { vus[s] = 1; n++; }
      if (await j.page.evaluate(function () { return !document.querySelector('#bandeau').hidden; })) echec('variété', 'défi déjà gagné au départ');
      await resout(j, 'variété ' + k); await j.page.waitForSelector('#suite', { timeout: 5000 });
      await ferme(j);
    }
    if (n < 3) echec('variété', 'seulement ' + n + ' départ(s) différent(s) sur 6 parties de la lampe de poche');
  });
  await scenario('taper partout très vite ne sert à rien : le plan se repose, montre où regarder, et ne bouge plus pendant ce temps', async function () {
    j = await ouvre(nav, W, H, { nom: 'tape partout', memoire: { 'circuits-atelier': JSON.stringify({ muet: true, prise: true, fait: { '4': 10, '7': 10 } }) } });
    await entre(j, '4');
    await j.page.evaluate(function () { document.querySelector('.lampion[data-n="6"]').click(); });      // « Le chemin tordu » : trois fils tournants
    function photo() { return j.page.evaluate(function () { return [].map.call(document.querySelectorAll('#plateau .case .rot'), function (r) { return r.style.transform; }).join('|'); }); }
    var cs = await j.page.evaluate(function () { return [].map.call(document.querySelectorAll('#plateau .case'), function (c) { var r = c.querySelector('.touche').getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2, tourne: c.classList.contains('tourne') }; }); });
    var fixes = cs.filter(function (c) { return !c.tourne; }), tournants = cs.filter(function (c) { return c.tourne; }), k;
    // six touches en moins de deux secondes, dont deux sur des pièces qui ne bougent pas
    // (un seul fil tourne, d'un seul cran : le défi ne peut pas se trouver gagné par ce test)
    for (k = 0; k < 6; k++) { var c = k === 1 ? tournants[2] : fixes[k]; await tape(j, c.x, c.y); }
    if (!(await j.page.evaluate(function () { return document.querySelector('#plateau').classList.contains('repos'); }))) echec('tape partout', 'pas de repos après six touches désordonnées');
    if (!/^Doucement/.test((await etat(j)).consigne)) echec('tape partout', 'pas de message « Doucement »');
    if (!(await j.page.evaluate(function () { return !!document.querySelector('#aides .anneau'); }))) echec('tape partout', 'le plan ne montre pas où regarder');
    var avant = await photo();
    for (k = 0; k < 10; k++) await tape(j, tournants[k % tournants.length].x, tournants[k % tournants.length].y);
    if ((await photo()) !== avant) echec('tape partout', 'les pièces tournent encore pendant le repos');
    await souffle(j);
    // cinq touches de suite sur la même pièce : plus d'un tour complet, ce n'est pas chercher
    await attendre(600);
    for (k = 0; k < 5; k++) await tape(j, tournants[0].x, tournants[0].y);
    if (!(await j.page.evaluate(function () { return document.querySelector('#plateau').classList.contains('repos'); }))) echec('tape partout', 'pas de repos après cinq touches sur la même pièce');
    await souffle(j);
    // un enfant qui cherche (trois quarts de tour sur un fil, puis un autre fil) n'est jamais arrêté
    await attendre(2100);
    for (k = 0; k < 3; k++) await tape(j, tournants[0].x, tournants[0].y);
    for (k = 0; k < 3; k++) await tape(j, tournants[1].x, tournants[1].y);
    if (await j.page.evaluate(function () { return document.querySelector('#plateau').classList.contains('repos'); })) echec('tape partout', 'un enfant appliqué est arrêté à tort');
    await resout(j, 'tape partout'); await j.page.waitForSelector('#suite', { timeout: 5000 });
    await ferme(j);
  });
  // pour information (le hasard n'est pas un test) : ce que donnent 150 touches au hasard, aussi vite que possible, sur chaque défi
  if (ARGS.hasard) await scenario('150 touches au hasard sur chaque défi (pour information)', async function () {
    var gagnes = [];
    for (var a = 0; a < 2; a++) {
      var age = a ? '7' : '4';
      j = await ouvre(nav, W, H, { nom: 'hasard', memoire: { 'circuits-atelier': JSON.stringify({ muet: true, prise: true, fait: { '4': 10, '7': 10 } }) } });
      await entre(j, age);
      var nb = await j.page.evaluate(function () { return document.querySelectorAll('.lampion').length; });
      for (var n = 0; n < nb; n++) {
        await j.page.evaluate(function (n) { document.querySelector('.lampion[data-n="' + n + '"]').click(); }, n);
        if ((await etat(j)).tri) continue;
        var cs = await j.page.evaluate(function () { return [].map.call(document.querySelectorAll('#plateau .case .touche'), function (el) { var r = el.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }); });
        var g = 12345 + n * 31 + a, k;
        for (k = 0; k < 150; k++) {
          g = (g * 16807) % 2147483647;
          await tape(j, cs[g % cs.length][0], cs[g % cs.length][1]);
          if (k % 10 === 9 && (await etat(j)).bandeau) break;
        }
        await attendre(450);
        if ((await etat(j)).bandeau) gagnes.push(age + ' ans défi ' + (n + 1) + ' (' + (k + 1) + ' touches)');
      }
      await ferme(j);
    }
    console.log('    défis gagnés : ' + (gagnes.length ? gagnes.join(' ; ') : 'aucun'));
  });
}

/* ------------------------------------------------------------------ fluidité (--perf) */
async function mesure(nav, taux) {
  var ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, deviceScaleFactor: 2, hasTouch: true, locale: 'fr-FR' });
  var page = await ctx.newPage();
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  await page.addInitScript(function () {
    try { if (!sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', '1'); localStorage.setItem('circuits-atelier', JSON.stringify({ muet: true, prise: true, fait: { '4': 9, '7': 9 }, hors: { '7': [10] } })); } } catch (x) { /* rien */ }
    window.__longues = [];
    try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { window.__longues.push(Math.round(e.duration)); }); }).observe({ entryTypes: ['longtask'] }); } catch (x) { /* rien */ }
    window.__images = function (ms) {
      return new Promise(function (ok) {
        var t0 = performance.now(), avant = t0, n = 0, pire = 0, lentes = 0;
        requestAnimationFrame(function f(t) {
          var d = t - avant; avant = t; n++;
          if (n > 1) { if (d > pire) pire = d; if (d > 34) lentes++; }
          if (t - t0 < ms) requestAnimationFrame(f); else ok({ ips: Math.round((n - 1) * 1000 / (t - t0)), pire: Math.round(pire), lentes: lentes });
        });
      });
    };
    // délai entre le toucher et la première image qui montre la réaction
    window.__reaction = function (sel, attendu) {
      return new Promise(function (ok) {
        var el = document.querySelector(sel), t0 = 0;
        function vu() { requestAnimationFrame(function (t) { requestAnimationFrame(function (t2) { ok(Math.round(t2 - t0)); }); }); }
        var obs = new MutationObserver(function () { obs.disconnect(); vu(); });
        obs.observe(document.querySelector(attendu), { attributes: true, childList: true, subtree: true });
        window.__depart = function () { t0 = performance.now(); };
        el.addEventListener('pointerdown', window.__depart, { capture: true, once: true });
      });
    };
  });
  var cdp = await ctx.newCDPSession(page);
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: taux });
  var j = { ctx: ctx, page: page, cdp: cdp, w: 1180, h: 820, erreurs: [] }, r = { taux: taux };
  var t0 = Date.now();
  await page.goto(base + '/jeu-circuits/index.html');
  await page.waitForSelector('#accueil .age');
  r.pret = await page.evaluate(function () { return new Promise(function (ok) { requestAnimationFrame(function () { requestAnimationFrame(function () { ok(Math.round(performance.now())); }); }); }); });
  r.accueil = await page.evaluate(function () { return window.__images(2500); });
  // entrée dans un défi : du toucher au plan de travail affiché
  var m = await milieu(j, '.age[data-age="7"]');
  var p = page.evaluate(function () { return window.__reaction('.age[data-age="7"]', 'body'); });
  await attendre(50); await page.touchscreen.tap(m[0], m[1]);
  // le clic suit le toucher : on mesure depuis pointerdown jusqu'à l'image qui suit le changement d'écran
  r.entree = await p;
  await page.waitForSelector('#jeu:not([hidden])');
  r.jeu = await page.evaluate(function () { return window.__images(2500); });
  // toucher une pièce tournante : délai jusqu'à la réaction
  var delais = [];
  for (var k = 0; k < 6; k++) {
    var sel = '#plateau .case.tourne';
    if (!(await page.$(sel))) break;
    var c = await milieu(j, sel + ' .touche');
    p = page.evaluate(function (s) { return window.__reaction(s, s); }, sel);
    await attendre(40); await page.touchscreen.tap(c[0], c[1]);
    delais.push(await p); await attendre(250);
  }
  delais.sort(function (a, b) { return a - b; });
  r.toucher = delais.length ? delais[Math.floor(delais.length / 2)] : -1; r.toucherMax = delais.length ? delais[delais.length - 1] : -1;
  // glisser une pièce : images par seconde pendant le geste
  var dep = await milieu(j, '#tiroir .piece:not(.partie)'), arr = await milieu(j, caseSel(5));
  var pi = page.evaluate(function () { return window.__images(1500); });
  await doigt(j, 'touchStart', dep[0], dep[1]);
  for (k = 1; k <= 60; k++) { await doigt(j, 'touchMove', dep[0] + (arr[0] - dep[0]) * k / 60 + 30 * Math.sin(k / 4), dep[1] + (arr[1] - dep[1]) * k / 60); await attendre(16); }
  await doigt(j, 'touchEnd');
  r.glisser = await pi;
  // réussite : circuit allumé, étincelles, bandeau
  await resout(j, 'perf');
  r.fete = await page.evaluate(function () { return window.__images(2500); });
  await page.waitForSelector('#suite'); await tapeSur(j, '#suite'); await attendre(400);
  r.final = await page.evaluate(function () { return window.__images(4000); });
  // au repos sur l'écran final, une fois le feu d'artifice fini : le canvas ne doit plus tourner
  r.longues = await page.evaluate(function () { return window.__longues; });
  r.total = Date.now() - t0;
  await ctx.close();
  // premier affichage quand la police met deux secondes à venir (Wi-Fi lent) : le jeu ne doit pas l'attendre
  ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, deviceScaleFactor: 2, hasTouch: true, locale: 'fr-FR' });
  page = await ctx.newPage();
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (rt) { setTimeout(function () { rt.fulfill({ status: 200, contentType: 'text/css', body: '' }).catch(function () {}); }, 2000); });
  cdp = await ctx.newCDPSession(page);
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: taux });
  await page.goto(base + '/jeu-circuits/index.html', { waitUntil: 'commit' });
  r.lente = await page.evaluate(function () {
    return new Promise(function (ok) {
      function lit() { var e = performance.getEntriesByName('first-contentful-paint')[0]; if (e) ok(Math.round(e.startTime)); else setTimeout(lit, 50); }
      lit();
    });
  });
  await ctx.close();
  return r;
}
async function fluidite(nav) {
  console.log('— fluidité (1180×820, écran ×2, processeur ralenti) —');
  console.log('  ralenti | prêt (ms) | 1er affichage, police lente de 2 s (ms) | accueil ips | entrée défi (ms) | jeu ips | toucher→réaction (ms, médiane/max) | glisser ips (pire image) | fête ips | final ips (pire) | tâches > 50 ms (nombre, pire)');
  var taux = [4, 6];
  for (var k = 0; k < taux.length; k++) {
    var r = await mesure(nav, taux[k]);
    var pire = r.longues.length ? Math.max.apply(null, r.longues) : 0;
    console.log('  ×' + r.taux + ' | ' + r.pret + ' | ' + r.lente + ' | ' + r.accueil.ips + ' | ' + r.entree + ' | ' + r.jeu.ips + ' | ' + r.toucher + ' / ' + r.toucherMax + ' | ' + r.glisser.ips + ' (' + r.glisser.pire + ' ms) | ' + r.fete.ips + ' | ' + r.final.ips + ' (' + r.final.pire + ' ms) | ' + r.longues.length + ', ' + pire + ' ms');
    if (!ARGS.url) {
      if (r.jeu.ips < 30) echec('fluidité ×' + r.taux, 'moins de 30 images par seconde en jeu (' + r.jeu.ips + ')');
      if (r.toucher > 150) echec('fluidité ×' + r.taux, 'réaction au toucher trop lente (' + r.toucher + ' ms)');
    }
  }
}

/* ------------------------------------------------------------------ */
(async function () {
  var s = null, nav = null;
  try {
    if (ARGS.url) base = String(ARGS.url).replace(/\/$/, '');
    else { s = await serveur(); base = 'http://127.0.0.1:' + s.address().port; }
    console.log('Serveur : ' + base + (ARGS.url ? ' (externe)' : ' (lancé par ce script)'));
    nav = await chromium.launch();
    if (ARGS.perf || ARGS['perf-seul']) await fluidite(nav);
    if (!ARGS['perf-seul']) {
      for (var k = 0; k < TAILLES.length && !ARGS['cas-seuls']; k++) await tourComplet(nav, TAILLES[k]);
      if (!ARGS['sans-cas']) await casDifficiles(nav);
    }
  } catch (x) { echec('script', (x && x.stack) || String(x)); }
  if (nav) await nav.close();
  if (s) s.close();
  console.log('\n' + nbVerifs + ' écrans contrôlés (cibles ≥ ' + MIN + ' px, débordements, hors écran, chevauchements).');
  console.log(echecs.length ? echecs.length + ' problème(s).' : 'Tout va bien.');
  process.exit(echecs.length ? 1 : 0);
})();
