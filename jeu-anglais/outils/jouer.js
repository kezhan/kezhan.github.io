#!/usr/bin/env node
// node jeu-anglais/outils/jouer.js [--perf] [--captures dossier] [--racine dossier] [--vite] [--scene mot] [--perf-seule [fichier.json]]
// Joue vraiment à « Hello ! Le voyage en ballon » dans Chromium (Playwright), par des touchers et des clics :
//   1. les huit escales aux deux âges, aux cinq tailles d'écran, jusqu'au bout (mise en page mesurée à chaque tour) ;
//   2. les erreurs (l'aide doit expliquer), puis les bêtises d'un enfant : taper partout, double toucher, deux doigts,
//      bouton retour, rechargement, écran qu'on tourne ;
//   3. les pannes : sauvegarde abîmée, mémoire interdite, paquet de cartes absent, son coupé, pas de voix
//      (aucune, pas d'anglaise, pas de française) ; chaque énoncé doit partir dans la bonne langue.
// Le script lit dans le jeu quelle est la bonne réponse (VoyageBallon.tour()), mais n'agit que par l'interface.
// Il lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
//   --perf        mesure aussi la fluidité, processeur ralenti 4 fois (médiane de 3 mesures)
//   --perf-seule  rien que la fluidité (et, avec un nom de fichier, les chiffres en JSON)
//   --captures    enregistre une image de chaque écran dans le dossier donné
//   --racine      sert un autre dossier que le site (pour mesurer une ancienne version)
//   --vite        une seule taille d'écran (1180x820)
//   --scene mot   seulement les scènes dont le nom contient ce mot (sans les parcours)
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(option('racine') || path.join(__dirname, '..', '..'));
var SCENE = option('scene'), CAPTURES = option('captures'), SEUL = !!option('perf-seule'), PERF = !!option('perf') || SEUL, VITE = !!option('vite');
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var MIN = 44, CLE = 'voyage-en-ballon-anglais', LIEUX = ['maison', 'parc', 'ecole', 'zoo', 'ferme', 'marche', 'plage', 'fete'];

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return !!vrai; }
function dit(s) { console.log(s); }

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

/* ───────── une fausse synthèse vocale : elle note ce qu'on lui fait dire, et dans quelle langue ───────── */
function fausseVoix(mode) {
  var dits = window.__dits = [];
  if (mode === 'absent') { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) { } try { delete window.SpeechSynthesisUtterance; window.SpeechSynthesisUtterance = undefined; } catch (e) { } return; }
  var LISTES = { deux: ['fr-FR', 'en-US', 'en-GB'], us: ['fr_FR', 'en_US'], fr: ['fr-FR', 'es-ES'], en: ['en-GB', 'de-DE'], zero: [], tard: [] };
  function voix(l) { return { lang: l, name: 'Voix ' + l, voiceURI: l, localService: true, default: false }; }
  var V = (LISTES[mode] || LISTES.deux).map(voix), ecoute = [];
  var synth = { pending: false, speaking: false, paused: false, onvoiceschanged: null,
    getVoices: function () { return V.slice(); },
    speak: function (u) { dits.push({ t: u.text, lang: u.lang, voix: u.voice ? u.voice.lang : null }); setTimeout(function () { if (u.onend) u.onend({}); }, 30); },
    cancel: function () { }, pause: function () { }, resume: function () { },
    addEventListener: function (n, f) { if (n === 'voiceschanged') ecoute.push(f); }, removeEventListener: function () { } };
  try { Object.defineProperty(window, 'speechSynthesis', { value: synth, configurable: true }); } catch (e) { window.__voixRatee = 1; }
  window.SpeechSynthesisUtterance = function (t) { this.text = t; this.lang = ''; this.voice = null; this.rate = 1; this.pitch = 1; this.volume = 1; };
  if (mode === 'tard') setTimeout(function () { V = LISTES.deux.map(voix); ecoute.forEach(function (f) { f({}); }); if (synth.onvoiceschanged) synth.onvoiceschanged({}); }, 600);
}

/* ───────── ouvrir une page ───────── */
// o : { taille, tactile, calme, voix, horloge, sansPaquet, init, memo (texte brut de la sauvegarde), sansAller }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || TAILLES[0];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: 1, hasTouch: !!o.tactile, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error') erreurs.push('console.error : ' + m.text()); });
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });   // pas de réseau pour l'essai
  if (o.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.fulfill({ status: 404, contentType: 'text/plain', body: 'absent' }); });
  await page.addInitScript(fausseVoix, o.voix || 'deux');
  if (o.init) await page.addInitScript(o.init);
  if (o.memo != null) await page.addInitScript(function (a) { if (!sessionStorage.getItem('__pose')) { sessionStorage.setItem('__pose', '1'); localStorage.setItem(a[0], a[1]); } }, [CLE, typeof o.memo === 'string' ? o.memo : JSON.stringify(o.memo)]);
  if (o.horloge) await page.clock.install();
  var j = { ctx: ctx, page: page, erreurs: erreurs, tactile: !!o.tactile, calme: !!o.calme, horloge: !!o.horloge, base: base,
    erreursJeu: function () { return erreurs.filter(function (e) { return !(o.sansPaquet && /Failed to load resource/.test(e)); }); } };
  if (!o.sansAller) { await page.goto(base + 'jeu-anglais/'); await page.waitForFunction(function () { return window.VoyageBallon && document.body.dataset.ecran; }); }
  return j;
}
// le temps qui passe : vrai, ou avancé d'un coup quand l'horloge de la page est factice (les parcours complets)
async function avance(j, ms) { if (j.horloge) { await j.page.clock.runFor(ms); await j.page.waitForTimeout(15); } else await j.page.waitForTimeout(ms); }
async function toucher(j, sel, n) { var l = typeof sel === 'string' ? j.page.locator(sel).first() : sel; for (var i = 0; i < (n == null ? 1 : n); i++) { if (j.tactile) await l.tap(); else await l.click(); } }
function ecran(page) { return page.evaluate(function () { return document.body.dataset.ecran; }); }
function sauvegarde(page) { return page.evaluate(function (c) { try { return JSON.parse(localStorage.getItem(c)); } catch (e) { return null; } }, CLE); }
function toutFait(n) { var f = { '4': {}, '7': {} }; LIEUX.slice(0, n == null ? 8 : n).forEach(function (l) { f['4'][l] = 3; f['7'][l] = 3; }); return { son: true, fait: f, mots: { '4': {}, '7': {} } }; }
async function attendre(j, f, arg, quoi, max) {          // attend qu'une condition devienne vraie, en faisant passer le temps
  for (var i = 0; i < (max || 40); i++) { if (await j.page.evaluate(f, arg)) return true; await avance(j, 250); }
  ok(false, 'bloqué : ' + quoi); return false;
}

/* ───────── où en est-on ───────── */
function tourEnCours(page) {
  return page.evaluate(function () {
    var R = window.VoyageBallon.tour(); if (!R || document.body.dataset.ecran !== 'jeu') return null;
    window.__r = R;
    var z = document.getElementById('zone'), st = z.querySelector('.stim'), p = [].slice.call(document.querySelectorAll('#perles i')), sorte = R.t, e;
    if (R.t === 'choix') { e = st && st.firstElementChild; sorte = (e ? (e.classList[0] || e.tagName.toLowerCase()) + (e.classList.contains('etoiles') ? '-etoiles' : '') : 'son') + (z.querySelector('.grille .chiffre') ? '-chiffres' : R.img ? '-images' : R.long ? '-repliques' : '-mots'); }
    if (R.t === 'ordre') sorte = R.genre;
    return { t: R.t, sorte: sorte, bon: R.bon, pieces: R.pieces || null, mots: R.mots || null, mot: R.mot || null, cartes: R.cartes || null, n: p.length, k: p.findIndex(function (x) { return x.classList.contains('ici'); }),
      opts: [].map.call(z.querySelectorAll('.grille .carte'), function (c) { return { k: c.dataset.k, id: c.dataset.id, texte: c.textContent.trim(), label: c.getAttribute('aria-label') || '' }; }) };
  });
}
function tourChange(j, quoi) { return attendre(j, function () { return document.body.dataset.ecran !== 'jeu' || window.VoyageBallon.tour() !== window.__r; }, null, quoi || 'le tour suivant n’arrive pas', 60); }

/* ───────── jouer ───────── */
async function tuile(j, t) {                    // la première tuile encore libre qui porte ce texte
  var n = await j.page.evaluate(function (t) { return [].findIndex.call(document.querySelectorAll('#zone .tuile'), function (x) { return !x.classList.contains('prise') && x.dataset.t === t; }); }, t);
  if (n < 0) { ok(false, 'tuile introuvable : ' + t); return; }
  await toucher(j, j.page.locator('#zone .tuile').nth(n));
}
async function seTromper(j, x) {                // une erreur exprès ; renvoie ce qu'on a touché, ou null si on ne peut pas se tromper ici
  var page = j.page, c;
  if (x.t === 'choix') { c = x.opts.filter(function (o) { return o.k !== x.bon; })[0]; await toucher(j, '#zone .grille .carte[data-k="' + c.k + '"]'); return c.k; }
  if (x.t === 'ordre') {
    var faux = await page.evaluate(function (pieces) { var pos = document.querySelectorAll('#zone .case.pleine').length, l = [].slice.call(document.querySelectorAll('#zone .tuile')); return l.findIndex(function (b) { return !b.classList.contains('prise') && b.dataset.t !== pieces[pos]; }); }, x.pieces);
    if (faux < 0) return null;
    await toucher(j, page.locator('#zone .tuile').nth(faux)); return 'tuile';
  }
  if (x.t === 'memoire') {
    var a = 0, b = x.cartes.findIndex(function (q) { return q.id !== x.cartes[0].id; });
    await toucher(j, '#zone .carte.memo[data-j="' + a + '"]'); await avance(j, 150); await toucher(j, '#zone .carte.memo[data-j="' + b + '"]'); await avance(j, 1800); return 'paire';
  }
  return null;
}
async function jouerJuste(j, x, age) {
  var page = j.page, i;
  if (x.t === 'decouvre') {
    for (i = 0; i < x.mots.length; i++) { await toucher(j, '#zone .carte[data-id="' + x.mots[i] + '"]'); await avance(j, 120); }
    if (String(age) === '7') await toucher(j, '#parti');
  } else if (x.t === 'choix') await toucher(j, '#zone .grille .carte[data-k="' + x.bon + '"]');
  else if (x.t === 'ordre') {
    for (i = await page.locator('#zone .case.pleine').count(); i < x.pieces.length; i++) { await tuile(j, x.pieces[i]); await avance(j, 60); }
  } else if (x.t === 'memoire') {
    var vus = {};
    for (i = 0; i < x.cartes.length; i++) {
      var id = x.cartes[i].id; if (vus[id]) continue; vus[id] = 1;
      var autre = x.cartes.findIndex(function (q, n) { return n > i && q.id === id; });
      await toucher(j, '#zone .carte.memo[data-j="' + i + '"]'); await avance(j, 150);
      await toucher(j, '#zone .carte.memo[data-j="' + autre + '"]'); await avance(j, 500);
    }
  }
}
async function allerSurLaCarte(j, age) {
  if (await ecran(j.page) === 'accueil') { await avance(j, 450); await toucher(j, '.age[data-age="' + age + '"]'); }      // un écran qui vient d'arriver n'écoute pas tout de suite (double toucher)
  await attendre(j, function () { return document.body.dataset.ecran === 'carte' && !!document.querySelector('#plan .lieu'); }, null, 'la carte n’arrive pas');
  await avance(j, 2200);
}
// joue une escale entière. o : { chaque(x, quand), erreurs (fonction x → vrai s'il faut se tromper d'abord), juste (faux : laisse la main) }
async function jouerEscale(j, age, i, o) {
  o = o || {};
  var page = j.page, nom = o.nom || '', tours = 0, sortes = {};
  await toucher(j, '#plan .lieu[data-i="' + i + '"] .touche');
  if (!await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, nom + ' l’escale ' + (i + 1) + ' ne démarre pas')) return null;
  for (;;) {
    await avance(j, 700);                       // l'enfant écoute la question
    var x = await tourEnCours(page);
    if (!x) break;
    tours++; sortes[x.sorte] = (sortes[x.sorte] || 0) + 1;
    if (x.t === 'choix') {
      var textes = x.opts.map(function (c) { return c.texte || c.label; });
      ok(textes.every(function (t, n) { return t && textes.indexOf(t) === n; }), nom + ' e' + (i + 1) + ' : deux réponses identiques ou vides (' + textes.join(' | ') + ')');
      ok(x.opts.filter(function (c) { return c.k === x.bon; }).length === 1, nom + ' e' + (i + 1) + ' : il faut une bonne réponse et une seule');
    }
    if (o.chaque) await o.chaque(x, 'avant');
    if (o.erreurs && o.erreurs(x)) {
      var touche = await seTromper(j, x);
      if (touche) { await avance(j, 400); if (o.chaque) await o.chaque(x, 'aide', touche); await avance(j, 900); }
    }
    await jouerJuste(j, x, age);
    if (o.chaque) { await avance(j, 300); if (await ecran(page) === 'jeu') await o.chaque(x, 'fait'); }
    if (!await tourChange(j, nom + ' e' + (i + 1) + ' tour ' + tours + ' (' + x.sorte + ') : la suite n’arrive pas')) return null;
    if (tours > 60) { ok(false, nom + ' : escale sans fin'); return null; }
  }
  ok(await ecran(page) === 'fin', nom + ' e' + (i + 1) + ' : la fin de l’escale s’affiche');
  await avance(j, 1600);
  return { tours: tours, sortes: sortes };
}

/* ───────── mesurer la mise en page ───────── */
function mesurer(page) {
  return page.evaluate(function (MIN) {
    var L = document.documentElement.clientWidth, H = document.documentElement.clientHeight, pb = [], e = document.body.dataset.ecran;
    function tous(s, racine) { return [].slice.call((racine || document).querySelectorAll(s)); }
    function nom(el) { var c = el.getAttribute('class'); return el.tagName.toLowerCase() + (el.id ? '#' + el.id : '') + (c ? '.' + String(c).trim().split(/\s+/).join('.') : '') + (el.dataset && (el.dataset.k || el.dataset.id || el.dataset.t || el.dataset.i) ? '[' + (el.dataset.k || el.dataset.id || el.dataset.t || el.dataset.i) + ']' : ''); }
    function visible(el) {
      if (el.closest('[hidden]')) return false;
      var st = getComputedStyle(el); if (st.visibility === 'hidden' || st.display === 'none') return false;
      var b = el.getBoundingClientRect(); return b.width > 0 && b.height > 0;
    }
    function boite(el) { var b = el.getBoundingClientRect(); return [b.left, b.top, b.right, b.bottom].map(Math.round); }
    function dans(el, cadre, quoi, marge) { var b = el.getBoundingClientRect(), m = marge == null ? 1.5 : marge; if (b.left < cadre.left - m || b.top < cadre.top - m || b.right > cadre.right + m || b.bottom > cadre.bottom + m) pb.push(quoi + ' : ' + nom(el) + ' [' + boite(el) + '] hors de [' + [cadre.left, cadre.top, cadre.right, cadre.bottom].map(Math.round) + ']'); }
    function croise(a, b) { return Math.min(a.right, b.right) - Math.max(a.left, b.left) > 2 && Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top) > 2; }
    var vue = { left: 0, top: 0, right: L, bottom: H };
    if (document.documentElement.scrollWidth > L + 1) pb.push('la page déborde en largeur');
    if (document.documentElement.scrollHeight > H + 1) pb.push('la page déborde en hauteur');
    // tout ce qu'on peut toucher : assez grand, et dans l'écran
    var cibles = tous('#barre a, #barre button, main button, main a, #plan .lieu .touche').filter(function (el) { return visible(el) && !el.disabled && !el.classList.contains('prise'); });
    cibles.forEach(function (el) {
      var b = el.getBoundingClientRect();
      if (b.width < MIN - 0.5 || b.height < MIN - 0.5) pb.push('cible trop petite : ' + nom(el) + ' ' + Math.round(b.width) + '×' + Math.round(b.height));
      if (!el.closest('#plan')) dans(el, vue, 'hors écran');
    });
    var barre = document.getElementById('barre').getBoundingClientRect();
    tous('#barre > *').filter(visible).forEach(function (el) { dans(el, barre, 'sort de la barre'); });
    var bs = tous('#barre > *').filter(visible);
    bs.forEach(function (a, n) { bs.slice(n + 1).forEach(function (b) { if (croise(a.getBoundingClientRect(), b.getBoundingClientRect())) pb.push('dans la barre, ' + nom(a) + ' chevauche ' + nom(b)); }); });
    if (e === 'accueil') tous('.affiche, .texte, .age, #grandBallon, h1, #voix').filter(visible).forEach(function (el) { dans(el, vue, 'hors écran'); });
    if (e === 'carte') {
      var plan = document.getElementById('plan').getBoundingClientRect(), et = tous('#plan .lieu .etiquette');
      tous('#plan .lieu .etiquette, #plan .lieu .pastille, #plan .lieu .dessin, #plan .lieu .score, #ballon').forEach(function (el) { dans(el, plan, 'sur la carte, hors de la vue', 2); });
      et.forEach(function (a, n) { et.slice(n + 1).forEach(function (b) { if (croise(a.getBoundingClientRect(), b.getBoundingClientRect())) pb.push('deux étiquettes se chevauchent : ' + a.textContent + ' / ' + b.textContent); }); });
      var bal = document.getElementById('ballon') || document.querySelector('#carte .ballon');
      if (bal) tous('#plan .lieu .etiquette, #plan .lieu .pastille').forEach(function (el) { if (croise(el.getBoundingClientRect(), bal.getBoundingClientRect())) pb.push('le ballon cache ' + (el.textContent || 'une pastille')); });
      var mc = document.getElementById('motCarte'); if (visible(mc)) dans(mc, vue, 'hors écran');
    }
    if (e === 'jeu') {
      var z = document.getElementById('zone'), zr = z.getBoundingClientRect(), pleine = { left: zr.left + z.clientLeft, top: zr.top + z.clientTop, right: zr.right - z.clientLeft, bottom: zr.bottom - z.clientTop };
      dans(z, vue, 'hors écran'); tous('#cote, #bulle, #kiko, #redire').filter(visible).forEach(function (el) { dans(el, vue, 'hors écran'); });
      tous('.stim, .stim > *, .grille, .grille > .carte, .cases, .case, .tuiles, .tuile, #parti, .groupe > svg', z).filter(visible).forEach(function (el) { dans(el, pleine, 'coupé par la zone de jeu'); });
      var cartes = tous('.grille > .carte, .tuile, .stim, .cases, #parti', z).filter(visible);
      function bouge(el) { return el.getAnimations && el.getAnimations().length > 0; }
      cartes.forEach(function (a, n) { cartes.slice(n + 1).forEach(function (b) { if (!a.contains(b) && !b.contains(a) && !bouge(a) && !bouge(b) && croise(a.getBoundingClientRect(), b.getBoundingClientRect())) pb.push(nom(a) + ' chevauche ' + nom(b)); }); });
      tous('.grille.img > .carte svg.img, .stim svg.grande, .face svg.img', z).filter(visible).forEach(function (el) { var b = el.getBoundingClientRect(); if (b.width < 40 || b.height < 40) pb.push('dessin trop petit : ' + nom(el.closest('.carte') || el) + ' ' + Math.round(b.width) + '×' + Math.round(b.height)); });
      var bulle = document.getElementById('bulle'), br = bulle.getBoundingClientRect();
      if (croise(br, zr)) pb.push('la bulle chevauche la zone de jeu');
      tous('#consigne, #aide, #aide > *, #redire', bulle).filter(visible).forEach(function (el) { dans(el, br, 'sort de la bulle', 2); });
      var enfants = tous('#consigne, #aide, #redire', bulle).filter(visible);
      enfants.forEach(function (a, n) { enfants.slice(n + 1).forEach(function (b) { if (croise(a.getBoundingClientRect(), b.getBoundingClientRect())) pb.push('dans la bulle, ' + nom(a) + ' chevauche ' + nom(b)); }); });
      var kiko = document.getElementById('kiko'); if (visible(kiko) && croise(kiko.getBoundingClientRect(), br)) pb.push('Kiko chevauche la bulle');
    }
    if (e === 'fin') {
      var f = document.getElementById('fin');
      if (f.scrollHeight > f.clientHeight + 1) pb.push('la fin ne tient pas à l’écran (il faut faire défiler : ' + f.scrollHeight + ' > ' + f.clientHeight + ')');
      tous('.diplome, .diplome > *, #finMots > *, .choix > *', f).filter(visible).forEach(function (el) { dans(el, vue, 'hors écran'); });
      var d = document.querySelector('.diplome').getBoundingClientRect(); tous('.diplome > *, #finMots > *, .choix > *', f).filter(visible).forEach(function (el) { dans(el, d, 'sort du diplôme', 6); });
    }
    // le texte coupé
    tous('#titre, #consigne, #aide, #aide span, .grille .carte:not(.indice), .replique, .tuile:not(.indice), .case, .gloss, #finTitre, #finMot, .age, .age > span, h1, .histoire, #voix, #motCarte, #cadeau, .gros, #finMots .vignette, .face .en, .face .pron, .grosNombre').filter(visible).forEach(function (el) {
      var marge = parseFloat(getComputedStyle(el).fontSize) * 0.4;        // une interligne serrée n'est pas un texte coupé
      if (el.scrollWidth > el.clientWidth + 1 || el.scrollHeight > el.clientHeight + marge) pb.push('texte coupé : ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' » (' + el.scrollWidth + '×' + el.scrollHeight + ' dans ' + el.clientWidth + '×' + el.clientHeight + ')');
    });
    tous('.grille .carte span, .grille .carte b, .tuile, .case, .face .en, .face .pron').filter(visible).forEach(function (el) { var p = el.closest('.carte, .tuile, .case'); if (p && p !== el) dans(el, p.getBoundingClientRect(), 'texte qui dépasse de sa carte', 1); });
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
// les animations d'arrivée se jouent en temps réel, même quand l'horloge est factice : on les mène à leur fin avant de mesurer et de photographier
function poser(page) { return page.evaluate(function () { document.getAnimations().forEach(function (a) { try { var t = a.effect && a.effect.getComputedTiming(); if (t && isFinite(t.endTime) && a.playState !== 'finished') a.finish(); } catch (e) { } }); }); }
async function controler(j, ou, image) {
  await poser(j.page);
  var pb = await mesurer(j.page);
  ok(!pb.length, ou + ' : ' + pb.join(' ; '));
  if (image !== false) await photo(j.page, ou);
}

/* ───────── les langues : chaque énoncé part-il avec la bonne voix ? ───────── */
var ANGLAIS = null;
async function vocabulaire(page) {
  if (ANGLAIS) return;
  var mots = await page.evaluate(function () { var M = window.Anglais.MOTS, l = []; Object.keys(M).forEach(function (k) { l.push(M[k].en, M[k].pl || '', M[k].adj || ''); }); return l.join(' '); });
  ANGLAIS = {};
  (mots + ' yes good well done great hello goodbye touch the your balloon it is a an i have like this my how are you am fine thank what name kiko sam see soon old seven here cake for morning night no not try again listen look').toLowerCase().split(/[^a-z]+/).forEach(function (m) { if (m) ANGLAIS[m] = 1; });
}
function estAnglais(t) { var l = t.toLowerCase().split(/[^a-zàâçéèêëîïôùûüœ’'-]+/).filter(Boolean); return l.length > 0 && l.every(function (m) { return ANGLAIS[m.replace(/[’'-]/g, '')] || m.split('-').every(function (x) { return ANGLAIS[x]; }); }); }
async function controlerLangues(j, ou, attendu) {     // attendu : { en: vrai/faux, fr: vrai/faux } = ces langues doivent-elles être dites ?
  await vocabulaire(j.page);
  var dits = await j.page.evaluate(function () { return window.__dits || []; }), en = 0, fr = 0, faux = [];
  dits.forEach(function (d) {
    var anglais = estAnglais(d.t), lang = String(d.lang || '').replace('_', '-');
    if (anglais) en++; else fr++;
    if (anglais && !/^en-(GB|US)$/i.test(lang)) faux.push('« ' + d.t + ' » (anglais) dit en ' + (d.lang || 'langue vide'));
    if (!anglais && !/^fr-FR$/i.test(lang)) faux.push('« ' + d.t + ' » (français) dit en ' + (d.lang || 'langue vide'));
    if (d.voix && String(d.voix).replace('_', '-').slice(0, 2).toLowerCase() !== lang.slice(0, 2).toLowerCase()) faux.push('« ' + d.t + ' » : voix ' + d.voix + ' pour la langue ' + d.lang);
    if (/^[a-z]{2}_/.test(String(d.lang))) faux.push('« ' + d.t + ' » : langue mal écrite (' + d.lang + ')');
  });
  ok(!faux.length, ou + ' : ' + faux.slice(0, 4).join(' ; ') + (faux.length > 4 ? ' … (' + faux.length + ')' : ''));
  if (attendu) {
    if (attendu.en != null) ok(attendu.en ? en > 0 : en === 0, ou + ' : anglais ' + (attendu.en ? 'jamais dit' : 'dit alors qu’il ne devrait pas (' + en + ')'));
    if (attendu.fr != null) ok(attendu.fr ? fr > 0 : fr === 0, ou + ' : français ' + (attendu.fr ? 'jamais dit' : 'dit alors qu’il ne devrait pas (' + fr + ')'));
  }
  return { en: en, fr: fr, dits: dits };
}

/* ───────── 1. tout le voyage, aux deux âges, à chaque taille ───────── */
async function parcours(nav, base, taille) {
  var nomT = taille[0] + 'x' + taille[1], tactile = taille[0] !== 1180;
  var j = await ouvrir(nav, base, { taille: taille, tactile: tactile, horloge: true }), page = j.page, a, i;
  await avance(j, 300); await controler(j, nomT + ' accueil');
  for (a = 0; a < 2; a++) {
    var age = a ? '7' : '4', vus = {}, toutes = {};
    await allerSurLaCarte(j, age); await controler(j, nomT + ' ' + age + 'ans carte depart');
    for (i = 0; i < 8; i++) {
      var r = await jouerEscale(j, age, i, { nom: nomT + ' ' + age + ' ans', chaque: async function (x, quand) {
        var cle = x.sorte + ' ' + quand, premier = !vus[cle] || (x.t === 'decouvre' && quand === 'avant' && taille[0] === 1180); vus[cle] = 1;
        if (quand === 'avant' || premier) await controler(j, nomT + ' ' + age + 'ans e' + (i + 1) + ' ' + x.sorte + (quand === 'avant' ? '' : ' ' + quand), premier);
      } });
      if (!r) { await j.ctx.close(); return; }
      Object.keys(r.sortes).forEach(function (s) { toutes[s] = 1; });
      await controler(j, nomT + ' ' + age + 'ans e' + (i + 1) + ' fin', i === 0 || i === 7 || (age === '7' && i === 2));
      var m = await sauvegarde(page);
      ok(m && m.fait[age][LIEUX[i]] === 3, nomT + ' ' + age + ' ans e' + (i + 1) + ' : escale notée avec 3 étoiles (' + (m && m.fait[age][LIEUX[i]]) + ')');
      ok(await page.locator('#cadeau').isVisible() && /cartes\/index\.html\?age=/.test(await page.locator('#cadeau').getAttribute('href') || ''), nomT + ' ' + age + ' ans e' + (i + 1) + ' : le paquet de cartes est offert, avec son adresse');
      ok(await page.locator('#finMots .vignette').count() >= 4, nomT + ' ' + age + ' ans e' + (i + 1) + ' : les mots de l’escale sont rappelés à la fin');
      await toucher(j, '#continuer');
      await allerSurLaCarte(j, age);
      if (i === 3 || i === 7) await controler(j, nomT + ' ' + age + 'ans carte apres e' + (i + 1));
    }
    var alb = await page.evaluate(function (a) { return JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}'); }, age);
    ok(alb.paquets === 8, nomT + ' ' + age + ' ans : 8 paquets posés dans l’album (' + alb.paquets + ')');
    var attendues = age === '4' ? ['decouvre', 'son-images', 'memoire'] : ['decouvre', 'img-mots', 'hp-mots', 'lettres', 'mots', 'replique-repliques', 'replique-images', 'hp-images', 'hp-chiffres', 'grosNombre-mots', 'groupe-etoiles-mots', 'groupe-mots'];
    ok(attendues.every(function (s) { return toutes[s]; }), nomT + ' ' + age + ' ans : toutes les activités ont été jouées (manque : ' + attendues.filter(function (s) { return !toutes[s]; }).join(', ') + ' ; vues : ' + Object.keys(toutes).join(', ') + ')');
    await toucher(j, '#maison');
    await attendre(j, function () { return document.body.dataset.ecran === 'accueil'; }, null, nomT + ' : retour à l’accueil');
  }
  await controlerLangues(j, nomT + ' langues des énoncés', { en: true, fr: true });
  ok(!j.erreursJeu().length, nomT + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
}

/* ───────── 2. les erreurs : l'aide explique, le mot raté revient ───────── */
async function erreursEtAides(nav, base, taille) {
  var nomT = taille[0] + 'x' + taille[1] + ' erreurs', j = await ouvrir(nav, base, { taille: taille, tactile: taille[0] !== 1180, horloge: true, memo: toutFait() }), page = j.page, a, n;
  for (a = 0; a < 2; a++) {
    var age = a ? '7' : '4', vus = {}, escales = age === '4' ? [0, 6] : [0, 1, 2, 3, 4, 5, 6, 7];
    await allerSurLaCarte(j, age);
    for (n = 0; n < escales.length; n++) {
      var i = escales[n], avant = 0, apres = 0;
      await jouerEscale(j, age, i, { nom: nomT + ' ' + age + ' ans', erreurs: function (x) { return !vus[x.sorte] && x.t !== 'decouvre'; }, chaque: async function (x, quand, touche) {
        if (quand === 'avant') { avant = x.n; return; }
        if (quand !== 'aide') return;
        vus[x.sorte] = 1;
        await controler(j, nomT + ' ' + age + 'ans e' + (i + 1) + ' ' + x.sorte + ' aide');
        if (x.t === 'memoire') return;
        var etat = await page.evaluate(function (a) {
          var M = window.Anglais.MOTS, aide = document.getElementById('aide'), R = window.VoyageBallon.tour();
          return { visible: !aide.hidden && aide.getBoundingClientRect().height > 0, texte: aide.textContent, cherche: !!aide.querySelector('.cherche') && aide.querySelector('.cherche').textContent.trim().length > 2, image: !!aide.querySelector('svg'), bon: M[a.bon] ? M[a.bon].en : null, bonFr: M[a.bon] ? M[a.bon].fr : null, choisi: M[a.touche] ? M[a.touche].en : null, n: document.querySelectorAll('#perles i').length, fautes: R.fautes };
        }, { bon: x.mot || x.bon, touche: touche });
        ok(etat.visible && (etat.texte.trim().length > 2 || etat.image), nomT + ' ' + age + ' ans ' + x.sorte + ' : après une erreur, une aide s’affiche');
        if (x.t === 'choix' && etat.choisi && etat.bon && x.mot === x.bon) ok(etat.texte.indexOf(etat.choisi) >= 0 && etat.cherche && (age !== '4' || etat.image), nomT + ' ' + age + ' ans ' + x.sorte + ' : l’aide nomme ce qu’on a touché (« ' + etat.choisi + ' ») et ce qu’on cherche — aide : « ' + etat.texte + ' »');
        if (x.mot) { apres = etat.n; var m = await sauvegarde(page); ok(m.mots[age][x.mot] && m.mots[age][x.mot].e > 0, nomT + ' ' + age + ' ans ' + x.sorte + ' : le mot raté (' + x.mot + ') est noté pour revenir'); }
        var dits = await page.evaluate(function () { return (window.__dits || []).slice(-4).map(function (d) { return d.t; }); });
        ok(dits.length > 0, nomT + ' ' + age + ' ans ' + x.sorte + ' : après une erreur, Kiko redit quelque chose');
      } });
      await controler(j, nomT + ' ' + age + 'ans e' + (i + 1) + ' fin apres erreurs', n === 0);
      await toucher(j, '#continuer'); await allerSurLaCarte(j, age);
    }
    await toucher(j, '#maison'); await attendre(j, function () { return document.body.dataset.ecran === 'accueil'; }, null, 'retour à l’accueil');
  }
  ok(!j.erreursJeu().length, nomT + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
}

/* ───────── 3. comme un enfant, et les pannes ───────── */
var SCENES = [];
function scene(nom, f) { SCENES.push({ nom: nom, f: f }); }

scene('temps réel 4 ans', async function (nav, base) {       // sans horloge factice : les vraies attentes du jeu
  var j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true }), t0 = Date.now();
  await allerSurLaCarte(j, '4');
  var r = await jouerEscale(j, '4', 0, { nom: 'temps réel 4 ans' });
  var duree = (Date.now() - t0) / 1000;
  ok(r && duree < 90, 'temps réel 4 ans : la première escale se joue en ' + Math.round(duree) + ' s (moins de 90)');
  var m = await sauvegarde(j.page); ok(m && m.fait['4'].maison === 3, 'temps réel 4 ans : escale notée');
  await controlerLangues(j, 'temps réel 4 ans', { en: true, fr: true });
  ok(!j.erreursJeu().length, 'temps réel 4 ans : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});
scene('temps réel 7 ans', async function (nav, base) {
  var j = await ouvrir(nav, base, { taille: [820, 1180], tactile: true });
  await allerSurLaCarte(j, '7');
  var r = await jouerEscale(j, '7', 0, { nom: 'temps réel 7 ans' });
  var m = await sauvegarde(j.page); ok(r && m && m.fait['7'].maison === 3, 'temps réel 7 ans : escale notée avec 3 étoiles');
  ok(await j.page.evaluate(function () { return document.querySelectorAll('#confettis i').length > 0; }), 'temps réel 7 ans : la fête lance des confettis');
  await controlerLangues(j, 'temps réel 7 ans', { en: true });
  ok(!j.erreursJeu().length, 'temps réel 7 ans : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

// un enfant qui tape partout, très vite, ne doit pas valider l'escale
async function tapePartout(j, age, graine) {
  var page = j.page, g = graine, n = 0;
  function hasard() { g = (g * 16807) % 2147483647; return g / 2147483647; }
  await toucher(j, '#plan .lieu[data-i="0"] .touche');
  await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'tape partout : l’escale ne démarre pas');
  while (await ecran(page) === 'jeu' && n++ < 900) {
    var b = await page.evaluate(function () { return [].slice.call(document.querySelectorAll('#zone button')).filter(function (x) { return !x.disabled && !x.classList.contains('prise'); }).map(function (x) { var r = x.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }); });
    if (b.length) { var c = b[Math.floor(hasard() * b.length)]; if (j.tactile) await page.touchscreen.tap(c[0], c[1]); else await page.mouse.click(c[0], c[1]); }
    await avance(j, 140);
  }
  return n;
}
[['4', 11], ['4', 2024], ['4', 77], ['7', 5]].forEach(function (q) {
  scene('tape partout ' + q[0] + ' ans (' + q[1] + ')', async function (nav, base) {
    var j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true }), page = j.page;
    await allerSurLaCarte(j, q[0]);
    var n = await tapePartout(j, q[0], q[1]);
    ok(await ecran(page) === 'fin', 'tape partout ' + q[0] + ' ans : même en tapant au hasard, l’escale se termine (' + n + ' touchers)');
    await avance(j, 1500);
    var m = await sauvegarde(page);
    ok(!(m && m.fait[q[0]].maison), 'tape partout ' + q[0] + ' ans (' + q[1] + ') : l’escale n’est PAS validée quand on tape au hasard (' + n + ' touchers)');
    ok(!await page.locator('#cadeau').isVisible(), 'tape partout ' + q[0] + ' ans (' + q[1] + ') : pas de paquet de cartes pour du hasard');
    await controler(j, 'tape partout ' + q[0] + ' ans fin', q[1] === 11 || q[0] === '7');
    if (await page.locator('#continuer').isVisible()) { await toucher(j, '#continuer'); await allerSurLaCarte(j, q[0]); ok(await page.locator('#plan .lieu[data-i="1"].ferme').count() === 1, 'tape partout ' + q[0] + ' ans : l’escale suivante reste fermée'); }
    ok(!j.erreursJeu().length, 'tape partout : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  });
});

scene('double toucher et deux doigts', async function (nav, base) {
  var j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true }), page = j.page, cdp = await j.ctx.newCDPSession(page);
  async function centre(sel) { var b = await page.locator(sel).first().boundingBox(); return { x: Math.round(b.x + b.width / 2), y: Math.round(b.y + b.height / 2) }; }
  async function deuxDoigts(a, b) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }, { x: b.x, y: b.y, id: 2 }] }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); }
  async function doubleTape(sel) { var c = await centre(sel); await page.touchscreen.tap(c.x, c.y); await page.touchscreen.tap(c.x, c.y); }
  // deux doigts sur les deux âges à la fois : on arrive sur une seule carte, sans erreur
  await deuxDoigts(await centre('.age[data-age="4"]'), await centre('.age[data-age="7"]'));
  await page.waitForTimeout(100);
  await allerSurLaCarte(j, '4');
  ok(await ecran(page) === 'carte', 'deux doigts sur les deux âges : on est sur la carte');
  // double toucher sur l'escale : une seule escale démarre
  await doubleTape('#plan .lieu[data-i="0"] .touche');
  await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'double toucher sur l’escale');
  await avance(j, 700);
  var x = await tourEnCours(page);
  ok(x && x.t === 'decouvre' && x.k === 0, 'double toucher sur l’escale : on commence bien au premier tour');
  await jouerJuste(j, x, '4'); await tourChange(j);
  await avance(j, 700); x = await tourEnCours(page);
  // double toucher sur la bonne réponse : un seul tour gagné
  await doubleTape('#zone .grille .carte[data-k="' + x.bon + '"]');
  await tourChange(j); await avance(j, 700);
  var y = await tourEnCours(page);
  ok(y && y.k === x.k + 1, 'double toucher sur la bonne image : on avance d’un seul tour (' + x.k + ' → ' + (y && y.k) + ')');
  // deux doigts, un sur la bonne image et un sur une mauvaise : pas d'erreur, le jeu continue
  var faux = y.opts.filter(function (o) { return o.k !== y.bon; })[0];
  await deuxDoigts(await centre('#zone .grille .carte[data-k="' + faux.k + '"]'), await centre('#zone .grille .carte[data-k="' + y.bon + '"]'));
  await avance(j, 1200);
  if (await page.evaluate(function () { return window.VoyageBallon.tour() === window.__r && !document.querySelector('#zone .carte.oui'); })) await toucher(j, '#zone .grille .carte[data-k="' + y.bon + '"]');
  await tourChange(j, 'après deux doigts, le jeu ne continue pas'); await avance(j, 700);
  var z = await tourEnCours(page);
  ok(z && z.k === y.k + 1, 'deux doigts sur deux images : on avance d’un seul tour');
  // on finit l'escale, puis double toucher sur « Continuer »
  for (;;) { x = await tourEnCours(page); if (!x) break; await jouerJuste(j, x, '4'); await tourChange(j); await avance(j, 700); }
  await avance(j, 1500);
  await doubleTape('#continuer'); await allerSurLaCarte(j, '4');
  ok(await ecran(page) === 'carte' && await page.locator('#plan .lieu').count() === 8, 'double toucher sur « Continuer » : la carte, une seule fois');
  // double toucher sur le bouton du son : il revient à son état
  var avant = await page.locator('#son').getAttribute('aria-pressed'); await doubleTape('#son');
  ok(await page.locator('#son').getAttribute('aria-pressed') === avant, 'double toucher sur le son : deux bascules');
  ok(!j.erreursJeu().length, 'double toucher : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('retour du navigateur et rechargement', async function (nav, base) {
  var j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true, sansAller: true }), page = j.page;
  await page.goto(base + 'jeux/index.html').catch(function () { });          // une page d'avant, comme si on venait de la liste des jeux
  await page.goto(base + 'jeu-anglais/'); await page.waitForFunction(function () { return window.VoyageBallon; });
  await allerSurLaCarte(j, '7');
  await toucher(j, '#plan .lieu[data-i="0"] .touche');
  await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'retour : l’escale démarre');
  await avance(j, 700);
  await page.goBack(); await page.waitForTimeout(150); await avance(j, 300);
  ok(/jeu-anglais/.test(page.url()) && await ecran(page) === 'carte', 'bouton retour pendant une escale : on revient à la carte, sans quitter le jeu (' + page.url().replace(base, '') + ', écran ' + await ecran(page).catch(function () { return '?'; }) + ')');
  if (/jeu-anglais/.test(page.url())) {
    await controler(j, 'retour navigateur carte', false);
    await page.goBack(); await page.waitForTimeout(150); await avance(j, 300);
    ok(/jeu-anglais/.test(page.url()) && await ecran(page) === 'accueil', 'bouton retour sur la carte : on revient au choix de l’âge');
    await page.goBack(); await page.waitForTimeout(300);
    ok(!/jeu-anglais/.test(page.url()), 'bouton retour à l’accueil : on quitte le jeu normalement');
    await page.goForward(); await page.waitForFunction(function () { return window.VoyageBallon; }); await page.waitForTimeout(100);
  } else { await page.goto(base + 'jeu-anglais/'); await page.waitForFunction(function () { return window.VoyageBallon; }); }
  // rechargement en pleine escale : on retrouve la carte de son âge, et ce qui était gagné
  if (await ecran(page) !== 'carte') await allerSurLaCarte(j, '7');
  var r = await jouerEscale(j, '7', 0, { nom: 'rechargement' });
  await toucher(j, '#continuer'); await allerSurLaCarte(j, '7');
  await toucher(j, '#plan .lieu[data-i="1"] .touche');
  await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'rechargement : la 2e escale démarre');
  await avance(j, 700); var x = await tourEnCours(page); await jouerJuste(j, x, '7'); await tourChange(j);
  await page.reload(); await page.waitForFunction(function () { return window.VoyageBallon && document.body.dataset.ecran; }); await page.waitForTimeout(150); await avance(j, 2500);
  var e = await ecran(page);
  ok(e === 'carte' && await page.evaluate(function () { return document.body.dataset.age; }) === '7', 'rechargement en pleine escale : on retrouve la carte des 7 ans (écran ' + e + ')');
  var m = await sauvegarde(page); ok(r && m && m.fait['7'].maison === 3 && !m.fait['7'].parc, 'rechargement : l’escale finie reste gagnée, celle en cours n’est pas notée');
  if (e === 'carte') {
    ok(await page.locator('#plan .lieu[data-i="1"].ici').count() === 1, 'rechargement : la carte montre la bonne prochaine escale');
    await controler(j, 'rechargement carte', false);
    await page.goBack(); await page.waitForTimeout(150); await avance(j, 300);
    ok(/jeu-anglais/.test(page.url()) && await ecran(page) === 'accueil', 'après rechargement, le bouton retour ramène au choix de l’âge (écran ' + await ecran(page).catch(function () { return '?'; }) + ')');
  }
  ok(!j.erreursJeu().length, 'retour et rechargement : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('écran qu’on tourne', async function (nav, base) {
  var j = await ouvrir(nav, base, { taille: [1180, 820], tactile: true, horloge: true }), page = j.page;
  await allerSurLaCarte(j, '4');
  await page.setViewportSize({ width: 820, height: 1180 }); await page.waitForTimeout(200); await avance(j, 400); await page.waitForTimeout(100);
  await controler(j, 'tourne carte en portrait');
  await toucher(j, '#plan .lieu[data-i="0"] .touche');
  await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'tourne : l’escale démarre');
  await avance(j, 700);
  await page.setViewportSize({ width: 1180, height: 820 }); await page.waitForTimeout(200); await avance(j, 400); await page.waitForTimeout(100);
  await controler(j, 'tourne decouverte en paysage');
  var x = await tourEnCours(page); await jouerJuste(j, x, '4'); await tourChange(j); await avance(j, 700);
  await page.setViewportSize({ width: 390, height: 844 }); await page.waitForTimeout(200); await avance(j, 400); await page.waitForTimeout(100);
  await controler(j, 'tourne question en petit');
  x = await tourEnCours(page); await jouerJuste(j, x, '4'); await tourChange(j, 'après avoir tourné l’écran, le jeu continue');
  ok(!j.erreursJeu().length, 'écran tourné : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('mouvement réduit', async function (nav, base) {
  var j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true, calme: true }), page = j.page;
  ok(await page.evaluate(function () { return document.getAnimations().length; }) === 0, 'mouvement réduit : aucune animation à l’accueil');
  await allerSurLaCarte(j, '4');
  ok(await page.evaluate(function () { return document.getAnimations().length; }) === 0, 'mouvement réduit : aucune animation sur la carte');
  var r = await jouerEscale(j, '4', 0, { nom: 'mouvement réduit', erreurs: function (x) { return x.t === 'choix' && x.k === 2; }, chaque: async function (x, quand) {
    if (quand === 'avant' || quand === 'aide') ok(await page.evaluate(function () { return document.getAnimations().length; }) === 0, 'mouvement réduit : aucune animation en jeu (' + x.sorte + ' ' + quand + ')');
    if (quand === 'aide') { await controler(j, 'mouvement reduit aide'); ok(await page.locator('#zone .carte.indice').count() === 1, 'mouvement réduit : l’indice reste visible sans animation'); }
  } });
  ok(r && await page.evaluate(function () { return document.getAnimations().length === 0 && document.querySelectorAll('#confettis i').length === 0; }), 'mouvement réduit : pas de confettis ni d’animation à la fin');
  await controler(j, 'mouvement reduit fin');
  ok(!j.erreursJeu().length, 'mouvement réduit : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('son coupé', async function (nav, base) {
  var j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true }), page = j.page;
  await toucher(j, '#son');
  ok(await page.locator('#son').getAttribute('aria-pressed') === 'true', 'son coupé : le bouton le montre');
  await controler(j, 'son coupe accueil');
  await page.evaluate(function () { window.__dits.length = 0; });
  await allerSurLaCarte(j, '4');
  var ecrit = 0;
  var r = await jouerEscale(j, '4', 0, { nom: 'son coupé', chaque: async function (x, quand) {
    if (quand === 'avant' && x.t === 'choix') { if (await page.evaluate(function (id) { var a = document.getElementById('aide'), M = window.Anglais.MOTS; return !a.hidden && a.textContent.indexOf(M[id].en) >= 0 && a.textContent.indexOf(M[id].pron) >= 0; }, x.bon)) ecrit++; if (ecrit === 1) await controler(j, 'son coupe question'); }
    if (quand === 'fait' && x.t === 'memoire') await controler(j, 'son coupe memoire');
  } });
  ok(r && ecrit >= 5, 'son coupé : chaque mot à trouver est écrit avec sa prononciation (' + ecrit + ' fois)');
  ok(await page.evaluate(function () { return window.__dits.length; }) === 0, 'son coupé : rien n’est dit');
  var m = await sauvegarde(page); ok(m && m.son === false, 'son coupé : le choix est gardé');
  await page.reload(); await page.waitForFunction(function () { return window.VoyageBallon; });
  ok(await page.locator('#son').getAttribute('aria-pressed') === 'true', 'son coupé : il reste coupé après rechargement');
  await toucher(j, '#son'); ok(await page.locator('#son').getAttribute('aria-pressed') === 'false', 'son : on peut le remettre');
  ok(!j.erreursJeu().length, 'son coupé : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

// les voix : toutes, aucune, pas d'anglaise, pas de française, pas de synthèse du tout, voix qui arrivent tard, codes « en_US »
[['deux', { en: true, fr: true }, false, ''], ['us', { en: true, fr: true }, false, ''], ['tard', { en: true, fr: true }, false, ''], ['fr', { en: false, fr: true }, true, 'anglais'],
  ['en', { en: true, fr: false }, false, 'français'], ['zero', null, true, 'voix'], ['absent', { en: false, fr: false }, true, 'voix']].forEach(function (q) {
  scene('voix ' + q[0], async function (nav, base) {
    var nom = 'voix « ' + q[0] + ' »', j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true, voix: q[0] }), page = j.page;
    ok(!await page.evaluate(function () { return window.__voixRatee; }), nom + ' : la fausse voix est en place');
    await page.waitForTimeout(q[0] === 'tard' ? 800 : 50); await avance(j, 1800);          // les voix arrivent parfois après la page : le jeu attend un instant avant de conclure
    var message = await page.locator('#voix').textContent(), sans = await page.evaluate(function () { return document.body.classList.contains('sans-voix'); });
    ok(sans === q[2], nom + ' : mode « mots écrits » ' + (q[2] ? 'attendu' : 'inattendu'));
    if (q[3]) ok(new RegExp(q[3], 'i').test(message), nom + ' : l’accueil le dit clairement (« ' + message + ' »)');
    else ok(!/pas de voix/i.test(message), nom + ' : pas de message d’alerte (« ' + message + ' »)');
    await controler(j, 'voix ' + q[0] + ' accueil');
    for (var a = 0; a < 2; a++) {
      var age = a ? '7' : '4', vu = 0;
      await allerSurLaCarte(j, age);
      var r = await jouerEscale(j, age, 0, { nom: nom + ' ' + age + ' ans', chaque: async function (x, quand) {
        if (quand !== 'avant' || x.t !== 'choix' || vu++) return;
        await controler(j, 'voix ' + q[0] + ' ' + age + 'ans question', q[2] || q[0] === 'en');
        if (q[2] && x.mot) ok(await page.evaluate(function (id) { var M = window.Anglais.MOTS, t = document.getElementById('jeu').textContent; return t.indexOf(M[id].en) >= 0; }, x.mot), nom + ' ' + age + ' ans : sans voix anglaise, le mot à trouver est écrit');
      } });
      var m = await sauvegarde(page); ok(r && m && m.fait[age].maison === 3, nom + ' ' + age + ' ans : l’escale se joue jusqu’au bout');
      await toucher(j, '#continuer'); await allerSurLaCarte(j, age); await toucher(j, '#maison');
      await attendre(j, function () { return document.body.dataset.ecran === 'accueil'; }, null, 'retour à l’accueil');
    }
    if (q[0] !== 'absent') await controlerLangues(j, nom, q[1]);
    ok(!j.erreursJeu().length, nom + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  });
});

// les sauvegardes abîmées : le jeu démarre, se joue, et répare
var ABIMEES = [['pas du JSON', '{"son":tru'], ['null', 'null'], ['un nombre', '42'], ['un tableau', '[1,2,3]'], ['du texte', '"bonjour"'], ['vide', ''],
  ['fait en nombres', '{"son":true,"fait":{"4":5,"7":"x"},"mots":{"4":7,"7":[]}}'],
  ['valeurs absurdes', '{"son":"non","fait":{"4":{"maison":"abc","parc":-3,"ecole":1e99,"zoo":null,"inconnu":3},"7":{"maison":99,"__proto__":{"x":1}}},"mots":{"4":{"mother":{"e":-5,"v":"beaucoup"},"father":{"e":1e9,"v":-1},"sister":null,"brother":"x","baby":{"e":null},"nimporte":{"e":2,"v":2}},"7":{"lion":[1,2]}}}'],
  ['fait sans mots', '{"fait":{"4":{},"7":{}}}'], ['mots nuls', '{"son":true,"fait":{"4":{"maison":3},"7":{}},"mots":{"4":null,"7":null}}'], ['énorme', '{"son":true,"fait":{"4":{},"7":{}},"mots":{"4":{"lion":{"e":3,"v":4,"x":"' + new Array(20000).join('z') + '"}},"7":{}}}']];
scene('sauvegardes abîmées', async function (nav, base) {
  for (var n = 0; n < ABIMEES.length; n++) {
    var nom = 'sauvegarde abîmée (' + ABIMEES[n][0] + ')', j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true, memo: ABIMEES[n][1] }), page = j.page;
    await allerSurLaCarte(j, '4');
    if (n === 7) await controler(j, 'sauvegarde absurde carte');
    var ouverte = await page.evaluate(function () { var l = [].slice.call(document.querySelectorAll('#plan .lieu')); return l.findIndex(function (x) { return x.classList.contains('ici'); }); });
    ok(ouverte >= 0 || n === 7, nom + ' : la carte montre une escale à jouer');
    var r = await jouerEscale(j, '4', Math.max(0, ouverte), { nom: nom });
    var m = await sauvegarde(page), propre = m && typeof m.son === 'boolean' && ['4', '7'].every(function (a) {
      return m.fait[a] && typeof m.fait[a] === 'object' && !Array.isArray(m.fait[a]) && Object.keys(m.fait[a]).every(function (k) { return LIEUX.indexOf(k) >= 0 && [1, 2, 3].indexOf(m.fait[a][k]) >= 0; }) &&
        m.mots[a] && typeof m.mots[a] === 'object' && Object.keys(m.mots[a]).every(function (k) { var f = m.mots[a][k]; return f && Number.isInteger(f.e) && f.e >= 0 && f.e <= 6 && Number.isInteger(f.v) && f.v >= 0; });
    });
    ok(r && propre, nom + ' : après une escale, la sauvegarde est propre (' + JSON.stringify(m).slice(0, 160) + ')');
    await toucher(j, '#continuer'); await allerSurLaCarte(j, '4'); await toucher(j, '#maison'); await avance(j, 300); await allerSurLaCarte(j, '7');
    ok(await page.locator('#plan .lieu').count() === 8, nom + ' : la carte des 7 ans se dessine aussi');
    ok(!j.erreursJeu().length, nom + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
});
scene('mémoire interdite', async function (nav, base) {
  var modes = [['getItem et setItem lèvent', function () { Storage.prototype.getItem = function () { throw new Error('interdit'); }; Storage.prototype.setItem = function () { throw new Error('plein'); }; }],
    ['localStorage lève', function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('SecurityError'); }, configurable: true }); Object.defineProperty(window, 'sessionStorage', { get: function () { throw new Error('SecurityError'); }, configurable: true }); }],
    ['mémoire pleine', function () { Storage.prototype.setItem = function () { throw new Error('QuotaExceededError'); }; }]];
  for (var n = 0; n < modes.length; n++) {
    var nom = 'mémoire interdite (' + modes[n][0] + ')', j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true, init: modes[n][1] }), page = j.page;
    await allerSurLaCarte(j, '7');
    var r = await jouerEscale(j, '7', 0, { nom: nom });
    ok(r && await page.locator('#finEtoiles .ok').count() === 3, nom + ' : l’escale se joue et les étoiles s’affichent');
    ok(!await page.locator('#cadeau').isVisible(), nom + ' : pas de paquet annoncé si l’album ne peut pas le garder');
    await toucher(j, '#continuer'); await allerSurLaCarte(j, '7');
    ok(await page.locator('#plan .lieu[data-i="1"].ici').count() === 1, nom + ' : la suite du voyage s’ouvre quand même (gardée le temps de la visite)');
    ok(!j.erreursJeu().length, nom + ' : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
});
scene('paquet de cartes absent', async function (nav, base) {
  var j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true, sansPaquet: true }), page = j.page;
  ok(await page.evaluate(function () { return !window.Paquet; }), 'paquet absent : le fichier manque bien (404)');
  await allerSurLaCarte(j, '4');
  var r = await jouerEscale(j, '4', 0, { nom: 'paquet absent' });
  ok(r && !await page.locator('#cadeau').isVisible(), 'paquet absent : pas de cadeau annoncé');
  var m = await sauvegarde(page); ok(m && m.fait['4'].maison === 3, 'paquet absent : l’escale est notée');
  await controler(j, 'paquet absent fin');
  ok(!j.erreursJeu().length, 'paquet absent : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('clavier', async function (nav, base) {
  var j = await ouvrir(nav, base, { taille: [1180, 820], horloge: true, memo: toutFait(1) }), page = j.page;
  await page.locator('.age[data-age="7"]').focus(); await page.keyboard.press('Enter');
  await allerSurLaCarte(j, '7');
  await page.locator('#plan .lieu[data-i="0"]').focus(); await page.keyboard.press('Enter');
  await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'clavier : Entrée ouvre l’escale');
  var ecrit = 0;
  for (;;) {
    await avance(j, 700); var x = await tourEnCours(page); if (!x) break;
    if (x.sorte === 'lettres') { for (var i = 0; i < x.pieces.length; i++) { await page.keyboard.press(x.pieces[i]); await avance(j, 60); } ecrit++; } else await jouerJuste(j, x, '7');
    if (!await tourChange(j, 'clavier : ' + x.sorte)) break;
  }
  ok(ecrit > 0 && await ecran(page) === 'fin', 'clavier : on peut écrire les mots au clavier (' + ecrit + ' mots)');
  ok(!j.erreursJeu().length, 'clavier : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('variété et révision', async function (nav, base) {
  // d'une partie à l'autre, les mots et leur ordre changent ; un mot raté à une escale revient plus tard
  var memo = toutFait(), j, page, series = [], n;
  memo.mots['4'] = { lion: { e: 4, v: 3 }, zebra: { e: 2, v: 2 } }; memo.mots['7'] = { lion: { e: 4, v: 3 } };
  for (n = 0; n < 4; n++) {
    j = await ouvrir(nav, base, { taille: [1024, 768], tactile: true, horloge: true, memo: memo }); page = j.page;
    await allerSurLaCarte(j, '4');
    var suite = [], revus = {};
    await jouerEscale(j, '4', 4, { nom: 'variété', chaque: async function (x, quand) { if (quand === 'avant') { suite.push(x.t === 'choix' ? x.bon : x.t); if (x.t === 'choix') revus[x.bon] = 1; } } });
    series.push(suite.join(','));
    ok(revus.lion || revus.zebra, 'révision : un mot raté au zoo (lion, zebra) revient à la ferme (' + suite.join(',') + ')');
    ok(!j.erreursJeu().length, 'variété : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
  ok(series.filter(function (s, i) { return series.indexOf(s) === i; }).length >= 3, 'variété : quatre parties de la même escale ne se ressemblent pas (' + series.filter(function (s, i) { return series.indexOf(s) === i; }).length + ' différentes sur 4)');
});

scene('les mots et leurs dessins', async function (nav, base) {
  var j = await ouvrir(nav, base, { taille: [1180, 820] }), page = j.page;
  var pb = await page.evaluate(function () {
    var A = window.Anglais, M = A.MOTS, pb = [];
    Object.keys(M).forEach(function (id) {
      var m = M[id], h;
      try { h = A.dessin(id); } catch (e) { pb.push(id + ' : dessin impossible (' + e.message + ')'); return; }
      if (!/<svg/.test(h) || h.length < 150 || /NaN|undefined/.test(h)) pb.push(id + ' : dessin vide ou abîmé');
      if (!m.en || !m.fr || !m.pron) pb.push(id + ' : anglais, français ou prononciation manquant');
      if (/ [!?:;]/.test(m.fr)) pb.push(id + ' : espace ordinaire avant une ponctuation haute');
      if (m.art && !/^an?$/.test(m.art)) pb.push(id + ' : article bizarre');
      if (m.art && (m.art === 'an') !== /^[aeiou]/.test(m.en)) pb.push(id + ' : a/an ne va pas avec ' + m.en);
    });
    // la prononciation est écrite pour un lecteur français : pas de r final (anglais britannique), pas de consonne finale qu'il croirait muette
    Object.keys(M).forEach(function (id) { M[id].pron.split(/[ -]/).slice(-1).forEach(function (p) { if (/[aeiouyâèêéïôù]r$|[^t]t$|[aeiouyâèêéïôù]s$|ez$/i.test(p)) pb.push(id + ' : prononciation « ' + M[id].pron + ' » à revoir'); }); });
    // la couleur s'accorde en français avec chaque vêtement qui peut être teint
    var ACC = { m: ['rouge', 'bleu', 'vert'], f: ['rouge', 'bleue', 'verte'], mp: ['rouges', 'bleus', 'verts'], fp: ['rouges', 'bleues', 'vertes'] };
    Object.keys(M).filter(function (id) { return M[id].teint; }).forEach(function (id) {
      var g = /^une /.test(M[id].fr) ? 'f' : /^un /.test(M[id].fr) ? 'm' : /^des (gants|pantalons)/.test(M[id].fr) ? 'mp' : 'fp';
      ['red', 'blue', 'green'].forEach(function (c, i) { if (M[c] && A.habille(id, c) !== M[id].fr + ' ' + ACC[g][i]) pb.push('accord : ' + A.habille(id, c)); });
      if (M.orange && !/ orange$/.test(A.habille(id, 'orange'))) pb.push('accord : ' + A.habille(id, 'orange'));
    });
    A.LIEUX.forEach(function (l) { l.themes.forEach(function (t) { if (!A.THEMES[t] || A.THEMES[t].length < 4) pb.push(l.id + ' : thème trop court ' + t); }); });
    return pb;
  });
  ok(!pb.length, 'mots : ' + pb.join(' ; '));
  // tout texte français affiché : pas d'espace ordinaire avant ! ? : ; ni d'apostrophe droite
  var sources = ['jeu-anglais/jeu.js', 'jeu-anglais/mots.js', 'jeu-anglais/index.html'].map(function (f) { return fs.readFileSync(path.join(RACINE, f), 'utf8'); });
  var typo = [];
  sources.forEach(function (s, n) {
    var txt = n === 2 ? s.replace(/<script[\s\S]*?<\/script>|<svg[\s\S]*?<\/svg>|<[^>]+>/g, '\n') : (s.replace(/\/\/[^\n]*/g, '').match(/'(?:[^'\\\n]|\\.)*'/g) || []).join('\n');
    txt.split('\n').forEach(function (l) {
      if (!/[àâçéèêëîïôùûœ]|\b(le|la|les|un|une|et|pour|tu|est)\b/i.test(l) || /[<>=(){}]|^'[.#]/.test(l) && n !== 2) return;
      if (/[a-zàâçéèêëîïôùûœ»] [!?:;]/i.test(l)) typo.push('espace ordinaire avant la ponctuation : ' + l.trim().slice(0, 60));
      if (/[a-zàâçéèêëîïôùûœ]'[a-zàâçéèêëîïôùûœ]/i.test(l.slice(1, -1)) && n !== 2) typo.push('apostrophe droite : ' + l.trim().slice(0, 60));
    });
  });
  ok(!typo.length, 'typographie française : ' + typo.slice(0, 6).join(' ; ') + (typo.length > 6 ? ' … (' + typo.length + ')' : ''));
  if (CAPTURES) {       // la planche de tous les dessins, en grand et à la plus petite taille de carte, pour les regarder un par un
    await page.evaluate(function () {
      var A = window.Anglais, h = '<div style="position:fixed;inset:0;z-index:99;background:#fff;overflow:auto;padding:10px;font:700 15px sans-serif" id="planche">';
      Object.keys(A.THEMES).forEach(function (t) {
        h += '<div style="display:flex;flex-wrap:wrap;gap:8px;margin-bottom:10px">';
        A.THEMES[t].forEach(function (id) { h += '<div style="width:128px;text-align:center"><div style="width:128px;height:128px;background:#f1f7ff;border:3px solid #3a2f52;border-radius:18px;padding:8px">' + A.dessin(id) + '</div>' + A.MOTS[id].en + ' · ' + A.MOTS[id].fr + '<div style="width:56px;height:56px;margin:2px auto;background:#f1f7ff;border:2px solid #3a2f52;border-radius:10px;padding:4px">' + A.dessin(id) + '</div></div>'; });
        h += '</div>';
      });
      document.body.insertAdjacentHTML('beforeend', h + '</div>'); document.body.style.overflow = 'visible';
    });
    for (var n = 0; n < 6; n++) { await page.evaluate(function (n) { document.getElementById('planche').scrollTop = n * 790; }, n); await photo(page, 'planche dessins ' + (n + 1)); }
  }
  ok(!j.erreursJeu().length, 'mots : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

/* ───────── la fluidité (--perf) : processeur ralenti 4 fois, 3 mesures, la médiane ───────── */
function sondes() {
  var S = window.__sondes = { images: [], longues: [], touchers: [], compte: 0 };
  S.lancer = function () { var moi = ++S.compte; requestAnimationFrame(function tour(t) { if (S.compte !== moi) return; S.images.push(t); requestAnimationFrame(tour); }); };
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { S.longues.push(Math.round(e.duration)); }); }).observe({ type: 'longtask', buffered: true }); } catch (e) { }
  // du doigt posé jusqu'à l'image qui montre la réaction (le premier changement de l'écran après le toucher)
  window.addEventListener('pointerdown', function (ev) {
    var t0 = ev.timeStamp, fini = false, obs = new MutationObserver(function () {
      if (fini) return; fini = true; obs.disconnect();
      requestAnimationFrame(function () { var c = new MessageChannel(); c.port1.onmessage = function () { S.touchers.push(Math.round(performance.now() - t0)); }; c.port2.postMessage(0); });
    });
    obs.observe(document.body, { subtree: true, childList: true, attributes: true, attributeFilter: ['class', 'hidden', 'data-ecran', 'aria-pressed'] });
    setTimeout(function () { obs.disconnect(); }, 3000);
  }, true);
}
function mediane(l) { var t = l.slice().sort(function (a, b) { return a - b; }); return t.length ? t[Math.floor(t.length / 2)] : 0; }
async function uneMesure(nav, base, taux) {
  var j = await ouvrir(nav, 'about:blank#', { taille: [1024, 768], tactile: true, init: sondes, sansAller: true });
  var page = j.page, cdp = await j.ctx.newCDPSession(page), r = {};
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: taux });
  await cdp.send('Performance.enable');
  async function compteurs() { var m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(function (x) { m[x.name] = x.value; }); return m; }
  async function phase(nom, ms) {
    await page.evaluate(function () { var S = window.__sondes; S.images = []; S.longues = []; S.lancer(); });
    var c0 = await compteurs(); await page.waitForTimeout(ms); var c1 = await compteurs();
    var m = await page.evaluate(function () { var S = window.__sondes, t = S.images, d = [], i; S.compte++; for (i = 1; i < t.length; i++) d.push(t[i] - t[i - 1]); return { n: d.length, duree: t.length > 1 ? t[t.length - 1] - t[0] : 0, pire: d.length ? Math.max.apply(null, d) : 0, longues: S.longues.length, longueMax: S.longues.length ? Math.max.apply(null, S.longues) : 0 }; });
    var n = Math.max(1, m.n);
    r[nom] = { ips: m.duree ? Math.round(m.n / m.duree * 10000) / 10 : 0, pire: Math.round(m.pire), longues: m.longues, longueMax: m.longueMax,
      script: Math.round((c1.ScriptDuration - c0.ScriptDuration) * 1000 / n * 100) / 100,                                   // ms de script par image
      travail: Math.round((c1.TaskDuration - c0.TaskDuration) * 1000 / n * 100) / 100,                                     // ms de fil principal par image (script, style, mise en page, peinture)
      style: Math.round(((c1.RecalcStyleDuration - c0.RecalcStyleDuration) + (c1.LayoutDuration - c0.LayoutDuration)) * 1000 / n * 100) / 100 };
  }
  async function delai(nom, geste) {
    await page.evaluate(function () { window.__sondes.touchers = []; });
    await geste(); await page.waitForTimeout(700);
    var t = await page.evaluate(function () { return window.__sondes.touchers; });
    r[nom].toucher = t.length ? t[0] : -1;
  }
  await page.goto(base + 'jeu-anglais/'); await page.waitForFunction(function () { return window.VoyageBallon && window.__sondes; });
  r.chargement = { longues: await page.evaluate(function () { return window.__sondes.longues.reduce(function (a, b) { return a + b; }, 0); }) };
  await page.waitForTimeout(800);
  await phase('accueil', 3000);
  await delai('accueil', function () { return toucher(j, '.age[data-age="4"]'); });
  await page.waitForTimeout(400);
  await phase('carte', 3000);                                          // le ballon vole vers la première escale, puis flotte
  await delai('carte', function () { return toucher(j, '#plan .lieu[data-i="0"] .touche'); });
  await page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; }, null, { timeout: 15000 });
  await page.waitForTimeout(900);
  var x = await tourEnCours(page); await jouerJuste(j, x, '4');
  await page.waitForFunction(function () { return window.VoyageBallon.tour() !== window.__r; }, null, { timeout: 15000 });
  await page.waitForTimeout(1200);
  await phase('jeu', 3000);                                            // une question posée, personne ne touche
  x = await tourEnCours(page);
  await delai('jeu', function () { return toucher(j, '#zone .grille .carte[data-k="' + x.bon + '"]'); });
  r.jeu.bonne = await (async function () { await page.evaluate(function () { var S = window.__sondes; S.images = []; S.longues = []; S.lancer(); }); await page.waitForTimeout(900); return page.evaluate(function () { var S = window.__sondes, t = S.images, pire = 0, i; S.compte++; for (i = 1; i < t.length; i++) pire = Math.max(pire, t[i] - t[i - 1]); return { pire: Math.round(pire), longues: S.longues.length }; }); })();
  for (;;) {                                                           // le reste de l'escale, jusqu'à la fête
    await page.waitForFunction(function () { return document.body.dataset.ecran !== 'jeu' || window.VoyageBallon.tour() !== window.__r; }, null, { timeout: 20000 });
    if (await ecran(page) !== 'jeu') break;
    await page.waitForTimeout(900); x = await tourEnCours(page); if (!x) break; await jouerJuste(j, x, '4');
  }
  await phase('fete', 3000);                                           // dès l'arrivée de la fête : étoiles, confettis, fanfare
  await delai('fete', function () { return toucher(j, '#finMots .vignette'); });
  ok(!j.erreursJeu().length, 'fluidité : erreurs JavaScript : ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
  return r;
}
async function fluidite(nav, base) {
  var TAUX = 4, essais = [], n, res = {};
  for (n = 0; n < 3; n++) essais.push(await uneMesure(nav, base, TAUX));
  dit('\nFluidité, processeur ralenti ' + TAUX + ' fois, tablette 1024x768 tactile, médiane de 3 mesures :');
  dit('  écran     images/s  pire image  script/image  fil principal/image  longues tâches (max)  toucher → réaction');
  ['accueil', 'carte', 'jeu', 'fete'].forEach(function (e) {
    var m = {}; ['ips', 'pire', 'script', 'travail', 'style', 'longues', 'longueMax', 'toucher'].forEach(function (k) { m[k] = mediane(essais.map(function (r) { return r[e][k]; })); });
    res[e] = m;
    dit('  ' + (e + '        ').slice(0, 9) + ' ' + String(m.ips).padStart(7) + ' ' + String(m.pire + ' ms').padStart(11) + ' ' + String(m.script + ' ms').padStart(13) + ' ' + String(m.travail + ' ms').padStart(20) + ' ' + String(m.longues + ' (' + m.longueMax + ' ms)').padStart(21) + ' ' + String(m.toucher + ' ms').padStart(18));
  });
  res.chargement = mediane(essais.map(function (r) { return r.chargement.longues; }));
  res.bonneReponse = { pire: mediane(essais.map(function (r) { return r.jeu.bonne.pire; })), longues: mediane(essais.map(function (r) { return r.jeu.bonne.longues; })) };
  dit('  longues tâches au chargement : ' + res.chargement + ' ms ; pendant les étoiles d’une bonne réponse : pire image ' + res.bonneReponse.pire + ' ms, ' + res.bonneReponse.longues + ' longue(s) tâche(s)');
  if (typeof option('perf-seule') === 'string') fs.writeFileSync(option('perf-seule'), JSON.stringify({ mediane: res, essais: essais }, null, 1));
  // les seuils : une tablette lente doit rester fluide
  ['accueil', 'carte', 'jeu', 'fete'].forEach(function (e) {
    ok(res[e].travail <= 8, 'fluidité ' + e + ' : fil principal ' + res[e].travail + ' ms par image (8 au plus)');
    ok(res[e].longues <= 1, 'fluidité ' + e + ' : ' + res[e].longues + ' longue(s) tâche(s) en 3 s (1 au plus)');
    ok(res[e].toucher >= 0 && res[e].toucher <= 250, 'fluidité ' + e + ' : toucher → réaction en ' + res[e].toucher + ' ms (250 au plus)');
  });
  return res;
}

/* ───────── tout lancer ───────── */
async function parLots(taches, n) {            // n pages à la fois, pas plus : la machine est partagée
  var i = 0;
  async function ouvrier() { while (i < taches.length) { var t = taches[i++]; try { await t(); } catch (e) { ok(false, 'exception : ' + (e && e.stack ? e.stack.split('\n').slice(0, 3).join(' / ') : e)); } } }
  var l = []; for (var k = 0; k < n; k++) l.push(ouvrier()); await Promise.all(l);
}
(async function () {
  var serveur = await servir(), base = 'http://127.0.0.1:' + serveur.address().port + '/', nav = await chromium.launch(), t0 = Date.now();
  try {
    if (!SEUL) {
      var tailles = VITE ? [TAILLES[0]] : TAILLES, taches = [];
      if (!SCENE) tailles.forEach(function (t) {
        taches.push(async function () { dit('parcours complet ' + t[0] + 'x' + t[1] + ' …'); await parcours(nav, base, t); });
        taches.push(async function () { dit('erreurs et aides ' + t[0] + 'x' + t[1] + ' …'); await erreursEtAides(nav, base, t); });
      });
      SCENES.filter(function (s) { return !SCENE || s.nom.indexOf(SCENE) >= 0; }).forEach(function (s) { taches.push(async function () { dit('scène : ' + s.nom + ' …'); await s.f(nav, base); }); });
      await parLots(taches, 2);
    }
    if (PERF) await fluidite(nav, base);
  } catch (e) { ok(false, 'exception : ' + (e && e.stack || e)); }
  await nav.close(); serveur.close();
  dit('\n' + faits + ' vérifications, ' + echecs.length + ' échec(s)' + (CAPTURES ? ', ' + nCapture + ' captures dans ' + CAPTURES : '') + ', ' + Math.round((Date.now() - t0) / 1000) + ' s');
  if (echecs.length) { dit('\nÉchecs :'); echecs.forEach(function (e) { dit('  ✗ ' + e); }); }
  process.exit(echecs.length ? 1 : 0);
})();
