#!/usr/bin/env node
// node jeu-espagnol/outils/jouer.js [--captures dossier] [--vite] [--scenes : les à-côtés seuls] [--age 4|7] [--taille 390x844]
// Joue vraiment à « ¡Hola! La fiesta des mots » dans Chromium (Playwright), par des touchers et des clics :
//   tous les stands aux deux âges, aux quatre tailles d'écran (téléphone debout et couché, tablette tactile, ordinateur à la souris),
//   avec une voix espagnole puis sans, avec des erreurs volontaires ; la mise en page est mesurée à chaque tour
//   (rien ne dépasse, aucun texte coupé, cibles d'au moins 44 px), et la console doit rester muette.
// Puis les à-côtés : clavier, sauvegarde abîmée, son coupé, paquet de cartes absent, retour du navigateur, animations réduites.
// Le script lit dans le jeu quelle est la bonne réponse (Fiesta.tour()), mais n'agit que par l'interface.
// Il lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..')), CAPTURES = option('captures'), VITE = !!option('vite'), AGE = option('age'), TAILLE = option('taille');
var TAILLES = [{ w: 390, h: 844, tactile: true }, { w: 844, h: 390, tactile: true }, { w: 1024, h: 768, tactile: true }, { w: 1366, h: 768, tactile: false }];
if (TAILLE) TAILLES = TAILLES.filter(function (t) { return t.w + 'x' + t.h === TAILLE; });
if (VITE) TAILLES = TAILLES.slice(0, 1);
var MIN = 44, CLE = 'fiesta-des-mots-espagnol';
var STANDS = { '4': ['puerta', 'pinata', 'loteria', 'animales', 'familia', 'frutas', 'gusto', 'escenario'], '7': ['puerta', 'pinata', 'loteria', 'animales', 'familia', 'calendario', 'mercado', 'letras', 'gemelos', 'escenario'] };

var echecs = [], faits = 0, vus = {};
function ok(vrai, quoi) { faits++; if (!vrai) { if (echecs.indexOf(quoi) < 0) { echecs.push(quoi); console.log('  ✗ ' + quoi); } } return !!vrai; }
function dit(s) { console.log(s); }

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

/* une fausse synthèse vocale : elle note ce qu'on lui fait dire, et dans quelle langue */
function fausseVoix(mode) {
  var dits = window.__dits = [];
  if (mode === 'absent') { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) { } try { window.SpeechSynthesisUtterance = undefined; } catch (e) { } return; }
  var LISTES = { deux: ['fr-FR', 'en-US', 'es-MX', 'es-ES'], mx: ['fr_FR', 'es_MX'], fr: ['fr-FR', 'en-GB'], es: ['es-ES', 'de-DE'], zero: [], tard: [] };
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

// o : { taille, calme, voix, horloge, sansPaquet, memo, sansAller }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || TAILLES[0];
  var ctx = await nav.newContext({ viewport: { width: t.w, height: t.h }, deviceScaleFactor: 1, hasTouch: !!t.tactile, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' || m.type() === 'warning') erreurs.push('console.' + m.type() + ' : ' + m.text()); });
  if (process.argv.indexOf('--police') < 0) await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });   // pas de réseau pour l'essai
  if (o.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.fulfill({ status: 404, contentType: 'text/plain', body: 'absent' }); });
  await page.addInitScript(fausseVoix, o.voix || 'deux');
  if (o.memo != null) await page.addInitScript(function (a) { if (!sessionStorage.getItem('__pose')) { sessionStorage.setItem('__pose', '1'); localStorage.setItem(a[0], a[1]); } }, [CLE, typeof o.memo === 'string' ? o.memo : JSON.stringify(o.memo)]);
  if (o.horloge !== false) await page.clock.install();
  var j = { ctx: ctx, page: page, erreurs: erreurs, tactile: !!t.tactile, taille: t, voix: o.voix || 'deux', horloge: o.horloge !== false, nom: t.w + 'x' + t.h,
    erreursJeu: function () { return erreurs.filter(function (e) { return !(o.sansPaquet && /Failed to load resource|404/.test(e)); }); } };
  if (!o.sansAller) { await page.goto(base + 'jeu-espagnol/'); await page.waitForFunction(function () { return window.Fiesta && document.body.dataset.ecran; }); await avance(j, 1700); }
  return j;
}
async function avance(j, ms) { if (j.horloge) { await j.page.clock.runFor(ms); await j.page.waitForTimeout(12); } else await j.page.waitForTimeout(ms); }
async function toucher(j, sel) {
  var l = typeof sel === 'string' ? j.page.locator(sel).first() : sel;
  if (typeof sel === 'string' && /\.pin/.test(sel)) {          // une piñata se balance sans fin : on vise son milieu, comme un doigt
    var b = await l.boundingBox(); if (!b) { ok(false, 'introuvable : ' + sel); return; }
    if (j.tactile) await j.page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); else await j.page.mouse.click(b.x + b.width / 2, b.y + b.height / 2); return;
  }
  if (j.tactile) await l.tap(); else await l.click();
}
function ecran(page) { return page.evaluate(function () { return document.body.dataset.ecran; }); }
function sauvegarde(page) { return page.evaluate(function (c) { try { return JSON.parse(localStorage.getItem(c)); } catch (e) { return null; } }, CLE); }
async function attendre(j, f, arg, quoi, max) {
  for (var i = 0; i < (max || 60); i++) { if (await j.page.evaluate(f, arg)) return true; await avance(j, 250); }
  ok(false, 'bloqué : ' + quoi + ' [' + j.nom + ']'); return false;
}
function tourEnCours(page) {
  return page.evaluate(function () {
    var R = window.Fiesta.tour(); if (!R || document.body.dataset.ecran !== 'jeu') return null;
    window.__r = R;
    return { t: R.t, genre: R.genre || '', bon: R.bon, libre: !!R.libre, attend: !!R.attend, pieces: R.pieces || null, mots: R.mots || null, mot: R.mot || null, cartes: R.cartes || null, mode: R.mode || '', n: R.n || 0, es: R.es || '', couleurs: R.couleurs || null, sansImage: !!R.sansImage,
      cls: document.getElementById('zone').className,
      opts: [].map.call(document.querySelectorAll('#zone .grille .carte'), function (c) { return c.dataset.k; }) };
  });
}
function tourChange(j, quoi) { return attendre(j, function () { return document.body.dataset.ecran !== 'jeu' || window.Fiesta.tour() !== window.__r; }, null, quoi || 'le tour suivant n’arrive pas', 80); }
function q(k) { return '"' + String(k).replace(/"/g, '\\"') + '"'; }

/* la mise en page d'un écran : rien hors de l'écran, rien hors de sa boîte, aucun texte coupé, des cibles assez grandes */
async function mesure(j, ou) {
  var r = await j.page.evaluate(function (MIN) {
    document.getAnimations().forEach(function (a) { try { var t = a.effect && a.effect.getComputedTiming(); if (t && isFinite(t.endTime)) a.finish(); } catch (e) { } });      // l'horloge du robot est factice : on mène au bout les animations d'entrée
    var soucis = [], W = innerWidth, H = innerHeight, d = document.documentElement, e = document.body.dataset.ecran;
    function visible(el) { var s = getComputedStyle(el); if (s.visibility === 'hidden' || s.display === 'none' || +s.opacity === 0) return false; var b = el.getBoundingClientRect(); return b.width > 0 && b.height > 0; }
    function nom(el) { return el.tagName.toLowerCase() + (el.id ? '#' + el.id : '') + (el.className && el.className.baseVal === undefined ? '.' + String(el.className).trim().replace(/\s+/g, '.') : '') + ' « ' + (el.textContent || '').trim().slice(0, 24) + ' »'; }
    if (d.scrollWidth > W + 1) soucis.push('la page déborde en largeur (' + d.scrollWidth + ' > ' + W + ')');
    var sec = document.getElementById(e), zone = document.getElementById('zone');
    if (e !== 'fin' && sec && sec.scrollHeight > sec.clientHeight + 2) soucis.push('l’écran ' + e + ' déborde en hauteur (' + sec.scrollHeight + ' > ' + sec.clientHeight + ')');
    if (e === 'jeu') {
      var z = zone.getBoundingClientRect();
      [].forEach.call(zone.querySelectorAll('button, .stim > *, .case, .ecrit, .fiche, .comptine, .vers p, .geste, .groupe, .gloss'), function (el) {
        if (!visible(el) || el.classList.contains('eclate')) return; var b = el.getBoundingClientRect();
        var m = el.classList.contains('pin') ? 8 : 1;      // une piñata penche en se balançant
        if (b.left < z.left - m || b.right > z.right + m || b.top < z.top - m || b.bottom > z.bottom + m) soucis.push('sort de la zone : ' + nom(el) + ' [' + Math.round(b.left - z.left) + ',' + Math.round(b.top - z.top) + ' ' + Math.round(b.width) + '×' + Math.round(b.height) + ' dans ' + Math.round(z.width) + '×' + Math.round(z.height) + ']');
      });
      var bu = document.getElementById('bulle').getBoundingClientRect(); if (bu.bottom > H + 1 || bu.top < 0) soucis.push('la bulle sort de l’écran');
      // les enfants directs de la zone ne doivent pas se chevaucher
      var k = [].filter.call(zone.children, function (el) { return visible(el) && getComputedStyle(el).position !== 'absolute'; }), a, b2, i, m;
      for (i = 0; i < k.length; i++) for (m = i + 1; m < k.length; m++) { a = k[i].getBoundingClientRect(); b2 = k[m].getBoundingClientRect(); if (Math.min(a.right, b2.right) - Math.max(a.left, b2.left) > 2 && Math.min(a.bottom, b2.bottom) - Math.max(a.top, b2.top) > 3) soucis.push('se chevauchent : ' + nom(k[i]) + ' et ' + nom(k[m])); }
    }
    [].forEach.call(document.querySelectorAll('main button, main a, #barre button, #barre a'), function (el) {
      if (!visible(el) || el.closest('[hidden]')) return; var b = el.getBoundingClientRect();
      if (b.right < 0 || b.left > W) return;
      if (b.left < -1 || b.right > W + 1 || b.top < -1 || (e !== 'fin' && b.bottom > H + 1)) soucis.push('hors de l’écran : ' + nom(el));
      if (b.width < MIN - 0.5 || b.height < MIN - 0.5) soucis.push('cible trop petite (' + Math.round(b.width) + '×' + Math.round(b.height) + ') : ' + nom(el));
    });
    [].forEach.call(document.querySelectorAll('#titre, #consigne, #aide, .carte, .carte b, .tuile, .case, .replique, .gloss, .question, .gros, .stand .nom, .ligne, .mouv, .fiche, .fiche p, .hp.ex, .vignette b, #finTitre, #finMot, #finPhrase, .age, .texte, .diplome, #motCarte, .t'), function (el) {
      if (!visible(el) || el.closest('[hidden]')) return;
      if (el.id === 'titre' || el.classList.contains('indice') || el.classList.contains('pret') || el.classList.contains('plein')) return;      // un halo dépasse exprès du bouton qu'il entoure
      if (el.id === 'titre') return;                       // le titre de la barre peut être abrégé par des points de suspension
      if (el.scrollWidth > el.clientWidth + 2 || (el.scrollHeight > el.clientHeight + 3 && getComputedStyle(el).overflowY !== 'visible')) soucis.push('texte coupé : ' + nom(el) + ' (' + el.scrollWidth + '×' + el.scrollHeight + ' dans ' + el.clientWidth + '×' + el.clientHeight + ')');
    });
    return soucis;
  }, MIN);
  r.forEach(function (s) { ok(false, ou + ' : ' + s); });
  if (!r.length) faits++;
}
async function capture(j, nom) {
  if (!CAPTURES) return; var cle = j.nom + '-' + nom; if (vus[cle]) return; vus[cle] = 1;
  await j.page.evaluate(function () { document.getAnimations().forEach(function (a) { try { var t = a.effect && a.effect.getComputedTiming(); if (t && isFinite(t.endTime)) a.finish(); } catch (e) { } }); });
  fs.mkdirSync(CAPTURES, { recursive: true }); await j.page.screenshot({ path: path.join(CAPTURES, cle.replace(/[^a-z0-9\-]+/gi, '_') + '.png') });
}

/* une erreur exprès ; renvoie vrai si on a pu se tromper ici */
async function seTromper(j, x) {
  var page = j.page;
  if (x.t === 'choix' && !x.libre) { var c = x.opts.filter(function (k) { return k !== x.bon; })[0]; if (c == null) return false; await toucher(j, '#zone .grille .carte[data-k=' + q(c) + ']'); return true; }
  if (x.t === 'ordre') {
    var faux = await page.evaluate(function (pieces) { var pos = document.querySelectorAll('#zone .case.pleine').length, l = [].slice.call(document.querySelectorAll('#zone .tuile')); return l.findIndex(function (b) { return !b.classList.contains('prise') && b.dataset.t !== pieces[pos]; }); }, x.pieces);
    if (faux < 0) return false; await toucher(j, page.locator('#zone .tuile').nth(faux)); return true;
  }
  if (x.t === 'memoire') { var b = x.cartes.findIndex(function (k) { return k.id !== x.cartes[0].id; }); await toucher(j, '#zone .carte.memo[data-j="0"]'); await avance(j, 150); await toucher(j, '#zone .carte.memo[data-j="' + b + '"]'); await avance(j, 1800); return true; }
  if (x.t === 'pinata') { var bon = await page.evaluate(function () { return window.Fiesta.tour().bon; }); await toucher(j, '#zone .pin:not(.eclate):not([data-k=' + q(bon) + '])'); return true; }
  if (x.t === 'panier') { await toucher(j, '#zone .fruit:not([data-id=' + q(x.mot) + '])'); if (x.mode === 'compte') { await avance(j, 800); await toucher(j, '#panier'); } return true; }
  if (x.t === 'dictee') { await toucher(j, '#zone .t[data-c="x"]'); await toucher(j, '#zone .t[data-c="ok"]'); await avance(j, 800); await toucher(j, '#zone .t[data-c="efface"]'); return true; }
  return false;
}
async function jouerJuste(j, x, age) {
  var page = j.page, i;
  if (x.t === 'decouvre') {
    for (i = 0; i < x.mots.length; i++) { await toucher(j, '#zone .carte[data-id="' + x.mots[i] + '"]'); await avance(j, 120); }
    if (String(age) === '7') await toucher(j, '#parti');
  } else if (x.t === 'choix') { await toucher(j, '#zone .grille .carte[data-k=' + q(x.bon) + ']'); if (x.attend) { await avance(j, 600); await capture(j, age + '-choix-reponse'); await mesure(j, j.nom + ' ' + age + ' ans, réponse lue'); await toucher(j, '#lasuite'); } }
  else if (x.t === 'ordre') {
    for (i = await page.locator('#zone .case.pleine').count(); i < x.pieces.length; i++) {
      var n = await page.evaluate(function (t) { return [].findIndex.call(document.querySelectorAll('#zone .tuile'), function (b) { return !b.classList.contains('prise') && b.dataset.t === t; }); }, x.pieces[i]);
      if (n < 0) { ok(false, 'tuile introuvable : ' + x.pieces[i]); return; }
      await toucher(j, page.locator('#zone .tuile').nth(n)); await avance(j, 60);
    }
  } else if (x.t === 'memoire') {
    var faits2 = {};
    for (i = 0; i < x.cartes.length; i++) {
      var id = x.cartes[i].id; if (faits2[id]) continue; faits2[id] = 1;
      var autre = x.cartes.findIndex(function (k, m) { return m > i && k.id === id; });
      await toucher(j, '#zone .carte.memo[data-j="' + i + '"]'); await avance(j, 150);
      if (i === 0) { await capture(j, age + '-memoire-ouverte'); await mesure(j, j.nom + ' ' + age + ' ans, mémoire ouverte'); }
      await toucher(j, '#zone .carte.memo[data-j="' + autre + '"]'); await avance(j, 500);
    }
  } else if (x.t === 'pinata') {
    for (i = 0; i < x.couleurs.length; i++) {
      var bon = await page.evaluate(function () { return window.Fiesta.tour().bon; });
      await toucher(j, '#zone .pin[data-k=' + q(bon) + ']'); await avance(j, 1700);
    }
  } else if (x.t === 'panier') {
    for (i = 0; i < x.n; i++) { await toucher(j, '#zone .fruit[data-id=' + q(x.mot) + ']:not(.dedans)'); await avance(j, 80); }
    if (x.mode === 'compte') { await capture(j, age + '-panier-plein'); await toucher(j, '#panier'); }
  } else if (x.t === 'repete') {
    await attendre(j, function () { var b = document.getElementById('atoi'); return b && !b.disabled; }, null, 'le bouton « à toi » ne s’ouvre pas');
    await mesure(j, j.nom + ' ' + age + ' ans, répéter prêt'); await toucher(j, '#atoi');
  } else if (x.t === 'comptine') {
    for (i = 0; i < 6; i++) { await avance(j, 300); if (i === 2) { await capture(j, age + '-comptine-3'); } await mesure(j, j.nom + ' ' + age + ' ans, comptine ligne ' + (i + 1)); await toucher(j, '#suite'); }
    await attendre(j, function () { var b = document.getElementById('suite'); return b && !b.disabled && b.classList.contains('pret'); }, null, 'la comptine entière ne finit pas', 120);
    await mesure(j, j.nom + ' ' + age + ' ans, comptine finie'); await toucher(j, '#suite');
  } else if (x.t === 'dictee') {
    for (i = 0; i < x.es.length; i++) { await toucher(j, '#zone .t[data-c=' + q(x.es.charAt(i).toLowerCase()) + ']'); await avance(j, 40); }
    await capture(j, age + '-dictee-ecrite'); await toucher(j, '#zone .t[data-c="ok"]');
  } else if (x.t === 'fiche') { await toucher(j, '#zone .hp.ex'); await avance(j, 200); await toucher(j, '#compris'); }
}
async function allerSurLaPlace(j, age) {
  if (await ecran(j.page) === 'accueil') { await avance(j, 450); await toucher(j, '.age[data-age="' + age + '"]'); }
  await attendre(j, function () { return document.body.dataset.ecran === 'carte'; }, null, 'la place n’arrive pas'); await avance(j, 1300);
}
// joue un stand en entier ; erreurs : une erreur volontaire tous les « erreurs » tours (0 = aucune)
async function jouerStand(j, age, i, erreurs) {
  var page = j.page, nom = j.nom + ' ' + age + ' ans ' + STANDS[age][i] + (j.voix === 'deux' ? '' : ' (voix ' + j.voix + ')'), n = 0, x, sortes = {};
  await toucher(j, '#place .stand[data-i="' + i + '"]');
  if (!await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, nom + ' : le stand ne s’ouvre pas')) return false;
  for (;;) {
    await avance(j, 520);
    x = await tourEnCours(page); if (!x) break;
    if (++n > 60) { ok(false, nom + ' : trop de tours'); return false; }
    var sorte = x.t + (x.genre ? '-' + x.genre : '') + (x.sansImage ? '-texte' : '') + (x.t === 'choix' ? '-' + x.cls.replace(/j-choix|arrive|\s/g, '') + (await page.locator('#zone .grille.img').count() ? 'img' : 'etiq') + x.opts.length : '');
    await capture(j, age + '-' + STANDS[age][i] + '-' + sorte); await mesure(j, nom + ', tour ' + n + ' (' + sorte + ')');
    sortes[sorte] = 1;
    if (erreurs && n % erreurs === 0) {
      if (await seTromper(j, x)) { await avance(j, 900); await capture(j, age + '-erreur-' + x.t + (x.genre ? '-' + x.genre : '')); await mesure(j, nom + ', tour ' + n + ' après une erreur (' + sorte + ')'); ok(x.t === 'memoire' || await page.evaluate(function () { return !document.getElementById('aide').hidden; }), nom + ', tour ' + n + ' (' + sorte + ') : l’erreur n’est pas expliquée'); }
    }
    await jouerJuste(j, x, age);
    if (!await tourChange(j, nom + ', tour ' + n + ' (' + sorte + ') ne finit pas')) return false;
  }
  ok(await ecran(page) === 'fin', nom + ' : pas d’écran de fin');
  if (await page.evaluate(function () { return document.getElementById('fin').classList.contains('presque'); })) {      // trop d'erreurs volontaires : le jeu demande de rejouer, on rejoue sans faute
    ok(erreurs > 0, nom + ' : stand à rejouer alors que tout était juste'); await avance(j, 900); await capture(j, age + '-fin-presque'); await mesure(j, nom + ', fin « presque »');
    await toucher(j, '#rejouer'); n = 0;
    for (;;) { await avance(j, 520); x = await tourEnCours(page); if (!x) break; if (++n > 60) { ok(false, nom + ' : trop de tours'); return false; } await jouerJuste(j, x, age); if (!await tourChange(j, nom + ', deuxième essai, tour ' + n + ' (' + x.t + ') ne finit pas')) return false; }
  }
  await avance(j, 900); await capture(j, age + '-fin-' + STANDS[age][i]); await mesure(j, nom + ', fin');
  var s = await sauvegarde(page);
  ok(s && s.fait && s.fait[age] && s.fait[age][STANDS[age][i]] >= 1, nom + ' : le stand n’est pas noté réussi');
  await toucher(j, '#finMots .vignette'); await avance(j, 500);
  await toucher(j, '#continuer');
  await attendre(j, function () { return document.body.dataset.ecran === 'carte'; }, null, nom + ' : retour à la place'); await avance(j, 1400);
  return true;
}
function texteVoix(j) { return j.page.evaluate(function () { return document.getElementById('voix').textContent; }); }      // lu dans la page, où le jeu garde son français même quand l'écran est traduit
function verifieVoix(j, dits, nom) {       // chaque énoncé part dans sa langue ; pas d'espagnol sans voix espagnole
  var es = dits.filter(function (d) { return /^es/i.test(d.lang); }), L = process.env.LANGUE_ROBOT || 'fr', fr = dits.filter(function (d) { return new RegExp('^(fr|' + L + ')', 'i').test(d.lang); });      // en anglais, le robot reçoit la phrase telle que le jeu l'envoie, avant sa traduction
  if (j.voix !== 'es' && j.voix !== 'zero' && !/ 7 ans /.test(nom)) ok(fr.length > 0, nom + ' : la langue choisie n’est jamais lue');      // dès 7 ans, le jeu ne dit presque que l'espagnol : les consignes se lisent
  if (j.voix === 'deux' || j.voix === 'mx') { ok(es.length > 5, nom + ' : presque rien n’est dit en espagnol (' + es.length + ')'); ok(es.every(function (d) { return d.voix && /^es/i.test(d.voix.replace('_', '-')); }), nom + ' : de l’espagnol dit avec une autre voix'); }
  if (j.voix === 'fr') ok(es.length === 0, nom + ' : de l’espagnol dit sans voix espagnole : ' + (es[0] && es[0].t));
  ok(fr.every(function (d) { return !/[¿¡]/.test(d.t); }), nom + ' : de l’espagnol lu par la voix française : ' + (fr.filter(function (d) { return /[¿¡]/.test(d.t); })[0] || {}).t);
  ok(dits.every(function (d) { return !/undefined|null|NaN|\.\./.test(d.t); }), nom + ' : énoncé abîmé : ' + (dits.filter(function (d) { return /undefined|null|NaN|\.\./.test(d.t); })[0] || {}).t);
}
async function parcours(nav, base, taille, age, voix, erreurs) {
  var j = await ouvrir(nav, base, { taille: taille, voix: voix }), i, nom = taille.w + 'x' + taille.h + ' ' + age + ' ans voix ' + voix;
  dit('• ' + nom + (erreurs ? ', une erreur tous les ' + erreurs + ' tours' : ', sans faute'));
  await capture(j, 'accueil-' + voix); await mesure(j, nom + ', accueil');
  await allerSurLaPlace(j, age); await capture(j, age + '-place-debut'); await mesure(j, nom + ', place');
  for (i = 0; i < STANDS[age].length; i++) if (!await jouerStand(j, age, i, erreurs)) break;
  await capture(j, age + '-place-fin'); await mesure(j, nom + ', place à la fin');
  var s = await sauvegarde(j.page);
  ok(s && STANDS[age].every(function (id) { return s.fait[age][id] >= 1; }), nom + ' : tous les stands ne sont pas réussis');
  verifieVoix(j, await j.page.evaluate(function () { return window.__dits; }), nom);
  ok(!j.erreursJeu().length, nom + ' : erreurs dans la console : ' + j.erreursJeu().slice(0, 3).join(' | '));
  await j.ctx.close();
}

/* ───────── les à-côtés ───────── */
async function scenes(nav, base) {
  var j, x, s, t;
  dit('• sauvegarde abîmée, mémoire pleine de bêtises');
  for (var memo of ['{{{', '[]', '{"son":"oui","fait":{"4":{"puerta":99,"x":1},"7":7},"mots":{"4":{"hola":{"e":-5,"v":"a"},"__proto__":{"e":1}}}}', 'null']) {
    j = await ouvrir(nav, base, { memo: memo }); await allerSurLaPlace(j, '4'); ok(await ecran(j.page) === 'carte', 'sauvegarde « ' + memo.slice(0, 12) + ' » : la place s’affiche'); ok(!j.erreursJeu().length, 'sauvegarde abîmée : ' + j.erreursJeu()[0]); await j.ctx.close();
  }
  dit('• sans paquet de cartes, animations réduites, aucune voix');
  j = await ouvrir(nav, base, { sansPaquet: true, calme: true, voix: 'zero', taille: TAILLES[0] }); await allerSurLaPlace(j, '4'); await jouerStand(j, '4', 0, 3);
  ok(await j.page.evaluate(function () { return document.getElementById('cadeau').hidden; }) !== false, 'sans paquet : pas de cadeau annoncé'); ok(!j.erreursJeu().length, 'sans paquet : ' + j.erreursJeu()[0]); await j.ctx.close();
  dit('• synthèse vocale absente du navigateur');
  j = await ouvrir(nav, base, { voix: 'absent' }); ok(/Pas de voix/.test(await texteVoix(j)), 'sans synthèse : l’accueil prévient'); await allerSurLaPlace(j, '7'); await jouerStand(j, '7', 0, 0); ok(!j.erreursJeu().length, 'sans synthèse : ' + j.erreursJeu()[0]); await j.ctx.close();
  dit('• voix qui arrivent en retard, voix « es_MX »');
  j = await ouvrir(nav, base, { voix: 'tard' }); await j.page.waitForTimeout(800); await avance(j, 200); ok(!/Pas de voix/.test(await texteVoix(j)), 'voix tardives : pas d’alerte une fois arrivées (« ' + await texteVoix(j) + ' »)'); await j.ctx.close();
  j = await ouvrir(nav, base, { voix: 'mx' }); await allerSurLaPlace(j, '4'); await jouerStand(j, '4', 0, 0); verifieVoix(j, await j.page.evaluate(function () { return window.__dits; }), 'voix es_MX'); await j.ctx.close();
  j = await ouvrir(nav, base, { voix: 'fr' }); ok(/Pas de voix espagnole/.test(await texteVoix(j)), 'sans voix espagnole : l’accueil prévient');
  await allerSurLaPlace(j, '4'); await toucher(j, '#place .stand[data-i="0"]'); await avance(j, 1500); await toucher(j, '#zone .carte'); await avance(j, 300);
  ok(await j.page.locator('#aide .pron').count() === 1, 'sans voix espagnole : la prononciation à la française s’affiche'); await j.ctx.close();
  dit('• son coupé : plus rien n’est dit, la prononciation s’affiche');
  j = await ouvrir(nav, base, {}); await toucher(j, '#son'); await allerSurLaPlace(j, '4'); await j.page.evaluate(function () { window.__dits.length = 0; }); await toucher(j, '#place .stand[data-i="0"]'); await avance(j, 1500); await toucher(j, '#zone .carte'); await avance(j, 300);
  ok(await j.page.evaluate(function () { return window.__dits.length; }) === 0, 'son coupé : la voix parle encore'); ok(await j.page.locator('#aide .pron').count() === 1, 'son coupé : pas de prononciation écrite');
  s = await sauvegarde(j.page); ok(s && s.son === false, 'son coupé : le choix est gardé'); await j.ctx.close();
  dit('• tous les stands ouverts, retour du navigateur, rechargement');
  j = await ouvrir(nav, base, { taille: TAILLES[TAILLES.length - 1] }); await allerSurLaPlace(j, '7'); await toucher(j, '#place .stand[data-i="4"]'); await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'ouvrir le cinquième stand');
  ok(await ecran(j.page) === 'jeu', 'un joueur tout neuf entre dans le cinquième stand : rien n’est fermé');
  await j.page.goBack(); await avance(j, 600); ok(await ecran(j.page) === 'carte' && await j.page.locator('#place .stand.ferme').count() === 0, 'de retour sur la place : aucun stand fermé');
  await avance(j, 800); await toucher(j, '#place .stand[data-i="0"]'); await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'ouvrir le premier stand');
  await j.page.goBack(); await avance(j, 600); ok(await ecran(j.page) === 'carte', 'retour du navigateur : du stand à la place');
  await j.page.reload(); await j.page.waitForFunction(function () { return window.Fiesta; }); await avance(j, 600); ok(await ecran(j.page) === 'carte', 'rechargement : on retrouve la place');
  await j.page.goBack(); await avance(j, 600); ok(await ecran(j.page) === 'accueil', 'retour du navigateur : de la place à l’accueil'); ok(!j.erreursJeu().length, 'navigation : ' + j.erreursJeu()[0]); await j.ctx.close();
  dit('• au clavier : choisir l’âge, un stand, écrire un mot avec les touches');
  j = await ouvrir(nav, base, { taille: TAILLES[TAILLES.length - 1], memo: { son: true, fait: { '7': { puerta: 3, pinata: 3, loteria: 3, animales: 3, familia: 3, calendario: 3, mercado: 3 } }, mots: {} } });
  await avance(j, 500); await j.page.focus('.age[data-age="7"]'); await j.page.keyboard.press('Enter'); await attendre(j, function () { return document.body.dataset.ecran === 'carte'; }, null, 'clavier : la place'); await avance(j, 1300);
  await j.page.focus('#place .stand[data-i="7"]'); await j.page.keyboard.press('Enter'); await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'clavier : le stand des lettres');
  for (t = 0; t < 30; t++) {
    await avance(j, 520); x = await tourEnCours(j.page); if (!x) break;
    if (x.t === 'dictee') { await j.page.evaluate(function () { if (document.activeElement) document.activeElement.blur(); }); for (var ch of x.es.toLowerCase()) { var nu = { 'á': 'a', 'é': 'e', 'í': 'i', 'ó': 'o', 'ú': 'u', 'ñ': 'n' }[ch]; if (nu) { await j.page.keyboard.press(ch === 'ñ' ? '~' : '\''); await j.page.keyboard.press(nu); } else await j.page.keyboard.press(ch === ' ' ? 'Space' : ch); } await avance(j, 100); ok(await j.page.evaluate(function (m) { return document.getElementById('ecrit').textContent.toLowerCase() === m.toLowerCase(); }, x.es), 'clavier : la dictée reçoit « ' + x.es + ' »'); await j.page.keyboard.press('Enter'); }
    else if (x.t === 'choix') { await j.page.focus('#zone .grille .carte[data-k=' + q(x.bon) + ']'); await j.page.keyboard.press('Enter'); }
    else await jouerJuste(j, x, '7');
    if (!await tourChange(j, 'clavier : tour ' + x.t)) break;
  }
  ok(await ecran(j.page) === 'fin', 'clavier : le stand des lettres se finit au clavier'); ok(!j.erreursJeu().length, 'clavier : ' + j.erreursJeu()[0]); await j.ctx.close();
  dit('• un enfant qui tape partout ne gagne pas le stand');
  j = await ouvrir(nav, base, { taille: TAILLES[0] }); await allerSurLaPlace(j, '4'); await toucher(j, '#place .stand[data-i="0"]'); await attendre(j, function () { return document.body.dataset.ecran === 'jeu'; }, null, 'ouvrir');
  for (t = 0; t < 40; t++) {
    await avance(j, 520); x = await tourEnCours(j.page); if (!x) break;
    if (x.t === 'choix') { for (var c of x.opts) { if (c !== x.bon) { await toucher(j, '#zone .grille .carte[data-k=' + q(c) + ']'); await avance(j, 750); } } await toucher(j, '#zone .grille .carte[data-k=' + q(x.bon) + ']'); }
    else await jouerJuste(j, x, '4');
    if (!await tourChange(j, 'tape partout : tour ' + x.t)) break;
  }
  ok(await j.page.evaluate(function () { return document.getElementById('fin').classList.contains('presque'); }), 'tape partout : le stand est à rejouer'); s = await sauvegarde(j.page); ok(!(s.fait['4'].puerta), 'tape partout : le stand n’est pas noté réussi'); await mesure(j, 'fin « presque »'); await capture(j, '4-fin-presque');
  await toucher(j, '#rejouer'); await avance(j, 600); ok(await ecran(j.page) === 'jeu', 'rejouer relance le stand'); ok(!j.erreursJeu().length, 'tape partout : ' + j.erreursJeu()[0]); await j.ctx.close();
}

(async function () {
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port + '/', nav = await chromium.launch(), k = 0;
  try {
    for (var taille of TAILLES) for (var age of ['4', '7']) {
      if (AGE && AGE !== age || ARG.indexOf('--scenes') >= 0) continue;
      // chaque taille et chaque âge : une fois avec la voix espagnole, une fois sans ; les erreurs changent de rythme
      await parcours(nav, base, taille, age, 'deux', k % 2 ? 2 : 3);
      await parcours(nav, base, taille, age, 'fr', k % 2 ? 3 : 2);
      k++;
    }
    if (!AGE && !TAILLE) await scenes(nav, base);
  } catch (e) { ok(false, 'le robot s’est arrêté : ' + (e && e.stack || e)); }
  await nav.close(); srv.close();
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec' + (echecs.length > 1 ? 's' : ''));
  process.exit(echecs.length ? 1 : 0);
})();
