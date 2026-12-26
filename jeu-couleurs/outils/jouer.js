#!/usr/bin/env node
// node outils/jouer.js : joue vraiment au labo des couleurs dans un navigateur (Playwright, Chromium), comme un enfant.
//   - les deux séries (4 et 7 ans) jusqu'au bout, deux fois, avec des erreurs, des touches en rafale, un retour à l'accueil
//     et un rechargement en pleine mission ;
//   - la série difficile (9), avec un joueur, six séries de suite aux 5 tailles, trois erreurs à chaque défi ;
//   - tous les écrans aux 5 tailles : cibles tactiles d'au moins 44 px, rien de coupé, rien hors de l'écran, pas de débordement,
//     espaces insécables de la ponctuation française ;
//   - les pannes : mémoire du navigateur pleine ou interdite, paquet.js absent, pas de synthèse vocale, sauvegarde ancienne ou abîmée ;
//   - aucune erreur JavaScript nulle part.
// Sort avec le code 1 si quelque chose ne passe pas. Les données des défis, elles, sont vérifiées par verifier.js (lancé ici aussi).
// Options : --perf        mesure aussi la fluidité, processeur ralenti 4 et 6 fois (images par seconde, longues tâches, délais)
//           --perf-seul   ne fait que ces mesures
//           --base=URL    joue une autre copie du jeu, déjà servie (par exemple l'ancienne version, pour comparer)
//           --captures=D  enregistre une image de chaque écran mesuré dans le dossier D
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), child = require('child_process');
var chromium = require('playwright').chromium;

var ARGS = process.argv.slice(2);
function option(nom) { var a = ARGS.filter(function (x) { return x === '--' + nom || x.indexOf('--' + nom + '=') === 0; })[0]; return a ? (a.split('=')[1] || true) : false; }
var PERF = option('perf') || option('perf-seul'), PERF_SEUL = option('perf-seul'), CAPTURES = option('captures'), BASE = option('base');
var TAILLES = [[1180, 820], [1024, 768], [820, 1180], [390, 844], [844, 390]];
var CLE = 'labo-couleurs';

var echecs = 0, reussites = 0;
function verifie(ok, texte) { if (ok) reussites++; else { echecs++; console.log('  ECHEC ' + texte); } return ok; }
function titre(t) { console.log('\n' + t); }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

/* ───────────── un petit serveur de fichiers sur la racine du site (pour que ../cartes/paquet.js et ../jeux/ existent) ───────────── */
var MIME = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml', '.json': 'application/json' };
function servir() {
  var racine = path.resolve(__dirname, '..', '..');
  return new Promise(function (ok) {
    var s = http.createServer(function (q, r) {
      var chemin = decodeURIComponent(q.url.split('?')[0]), f = path.join(racine, chemin);
      if (f.indexOf(racine) !== 0) { r.writeHead(403); r.end(); return; }
      fs.stat(f, function (e, st) {
        if (!e && st.isDirectory()) f = path.join(f, 'index.html');
        fs.readFile(f, function (e2, d) {
          if (e2) { r.writeHead(404); r.end('absent'); return; }
          r.writeHead(200, { 'Content-Type': MIME[path.extname(f)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d);
        });
      });
    });
    s.listen(0, '127.0.0.1', function () { ok({ serveur: s, base: 'http://127.0.0.1:' + s.address().port + '/' + path.basename(path.resolve(__dirname, '..')) + '/' }); });
  });
}

/* ───────────── ouvrir une page, écouter ses erreurs ───────────── */
// une fausse voix : elle note tout ce que le jeu dit, pour relire les phrases et vérifier que la consigne est bien dite
function fausseVoix() {
  window.__dits = [];
  var faux = { speak: function (u) { window.__dits.push(String(u.text)); }, cancel: function () {}, getVoices: function () { return []; }, addEventListener: function () {} };
  try { Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true }); } catch (e) { /* tant pis */ }
  if (!window.SpeechSynthesisUtterance) window.SpeechSynthesisUtterance = function (t) { this.text = t; };
}
async function ouvrir(nav, o) {
  o = o || {};
  var t = o.taille || [1024, 768];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: o.dense || 1, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference', locale: 'fr-FR' });
  if (!o.sansFausseVoix) await ctx.addInitScript(fausseVoix);
  if (o.avant) await ctx.addInitScript(o.avant, o.avantArg);
  // la police vient d'un autre site : sans réseau, le jeu retombe sur la police du système. Ce n'est pas une erreur du jeu.
  if (o.sansPolice) await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  if (o.sansPaquet) await ctx.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('erreur JS : ' + e.message); });
  page.on('console', function (m) {
    if (m.type() !== 'error') return;
    var txt = m.text(), ou = (m.location() || {}).url || '';
    if (/fonts\.(googleapis|gstatic)/.test(txt + ou)) return;
    if (o.sansPaquet && /paquet\.js|ERR_FAILED/.test(txt + ou)) return;
    erreurs.push('console.error : ' + txt + ' ' + ou);
  });
  return { ctx: ctx, page: page, erreurs: erreurs };
}
async function fermer(x, nom) { verifie(!x.erreurs.length, nom + ' : ' + x.erreurs.length + ' erreur(s) JavaScript' + (x.erreurs.length ? ' — ' + x.erreurs.slice(0, 3).join(' | ') : '')); await x.ctx.close(); }

/* ───────────── lire l'écran, toucher, résoudre ───────────── */
function toucher(page, sel) { return page.locator(sel).first().tap({ force: true, timeout: 8000 }); }
function lire(page) {
  return page.evaluate(function () {
    var q = function (s) { return document.querySelector(s); }, tous = function (s) { return [].slice.call(document.querySelectorAll(s)); }, labo = q('#labo');
    return {
      ecran: document.body.dataset.ecran, mode: labo.dataset.mode, nom: q('#nomCible').textContent, consigne: q('#consigne').textContent,
      bravo: !q('#bravo').hidden, aide: q('#aide').hidden ? '' : q('#aide').textContent,
      rang: tous('#progres li').findIndex(function (l) { return l.classList.contains('ici'); }),
      gouttes: tous('#puces li b').reduce(function (n, b) { return n + (+b.textContent || 0); }, 0),
      pots: tous('#etagere .pot').map(function (b) { return b.dataset.pig; }),
      brille: tous('#etagere .brille').map(function (b) { return b.dataset.pig || b.dataset.lum; }),
      signes: tous('#etagere .pot[data-signe]').length, recette: !!q('#indices .recette b') && !/\?/.test(q('#indices .recette').textContent),
      dits: (window.__dits || []).slice()
    };
  });
}
// le défi affiché, retrouvé par le nom écrit sous le modèle (l'ordre et les variantes changent d'une série à l'autre)
function defiCourant(page, age) {
  return page.evaluate(function (age) {
    var C = window.Couleurs, D = window.Defis, nom = document.querySelector('#nomCible').textContent, formes = [];
    D[age].forEach(function (d) { formes = formes.concat(D.formes ? D.formes(d) : [d]); });
    var f = formes.filter(function (d) { return d.lumiere ? (d.ombres ? /^ombres/.test(nom) : !/^ombres/.test(nom) && C.nomLumiere(d.lumiere) === nom) : (d.teinte || C.nom(C.peinture(d.cible))) === nom; })[0];
    return f ? JSON.parse(JSON.stringify(f)) : null;
  }, age);
}
function manquant(d) { var r = {}; Object.keys(d.cible).forEach(function (k) { var n = d.cible[k] - ((d.base || {})[k] || 0); if (n > 0) r[k] = n; }); return r; }
function totalDe(r) { return Object.keys(r || {}).reduce(function (n, k) { return n + r[k]; }, 0); }
async function regler(page, lum) {
  for (var k of ['r', 'v', 'b']) for (var essais = 0; essais < 4; essais++) {
    var n = +(await page.getAttribute('.projo[data-lum="' + k + '"]', 'data-niveau'));
    if (n === lum[k]) break;
    await toucher(page, '.projo[data-lum="' + k + '"]'); await pause(40);
  }
}
async function resoudre(page, age, d) {
  if (d.lumiere) { await regler(page, d.lumiere); await toucher(page, '#valider'); }
  else {
    var m = manquant(d);
    for (var k of Object.keys(m)) for (var i = 0; i < m[k]; i++) { await toucher(page, '.pot[data-pig="' + k + '"]'); await pause(60); }
    if (age === 7) { await pause(80); await toucher(page, '#valider'); }
  }
  await page.waitForSelector('#bravo:not([hidden])', { timeout: 12000 });
}
async function passer(page) { await pause(120); await toucher(page, '#suivant'); await page.waitForSelector('#bravo', { state: 'hidden', timeout: 5000 }); await pause(150); }
function attendreAide(page) { return page.waitForSelector('#aide:not([hidden])', { timeout: 12000 }); }
// à 4 ans, après une erreur, le bocal se vide tout seul : on attend qu'il soit revenu à son état de départ
function attendreRetour(page, n) {
  return page.waitForFunction(function (n) { return [].slice.call(document.querySelectorAll('#puces li b')).reduce(function (t, b) { return t + (+b.textContent || 0); }, 0) === n; }, n, { timeout: 12000 }).then(function () { return pause(120); });
}
function memoire(page) { return page.evaluate(function (cle) { try { return JSON.parse(localStorage.getItem(cle) || 'null'); } catch (e) { return 'illisible'; } }, CLE); }
function sansAccents(t) { return String(t).replace(/\u00a0/g, ' ').replace(/\s+/g, ' ').trim(); }
async function vider7(page) { if (await page.isEnabled('#vider')) await toucher(page, '#vider'); await pause(80); }

/* ───────────── 1. une série entière, jouée comme un enfant ───────────── */
async function jouerSerie(page, age, o) {
  var nom = age + ' ans' + (o.tour ? ' (série ' + (o.tour + 1) + ')' : ''), vus = [];
  for (var r = 0; r < 10; r++) {
    var e = await lire(page), d = await defiCourant(page, age);
    if (!verifie(e.ecran === 'labo' && e.rang === r && !!d, nom + ' défi ' + (r + 1) + ' : affiché et reconnu (« ' + e.nom + ' », rang ' + e.rang + ')')) return null;
    vus.push(d.teinte || e.nom);
    verifie(e.dits.length && sansAccents(e.dits[e.dits.length - 1]).indexOf(sansAccents(e.consigne).slice(0, 30)) === 0, nom + ' défi ' + (r + 1) + ' : la consigne est dite à voix haute');
    var depart = totalDe(d.base);

    if (o.enfant && age === 4 && r === 0) {
      // deux fois le même pot : une erreur, l'aide dit ce qu'on a fait et montre un pot
      var faux = e.pots.filter(function (k) { return !d.cible[k]; })[0] || e.pots[0];
      await toucher(page, '.pot[data-pig="' + faux + '"]'); await toucher(page, '.pot[data-pig="' + faux + '"]');
      await attendreAide(page); var a = await lire(page);
      verifie(/^(Ça fait d|Le (noir fonce|blanc éclaircit) )/.test(a.aide) && a.brille.length === 1, nom + ' : après une erreur, l’aide nomme la couleur obtenue et un pot brille (« ' + a.aide + ' »)');
      verifie(a.dits[a.dits.length - 1] === sansAccents(a.aide), nom + ' : l’aide est dite à voix haute');
      await attendreRetour(page, depart);
      // le pot qui brille, deux fois : il cesse de briller après sa goutte, puis deuxième erreur, tous les bons pots brillent
      await toucher(page, '.pot[data-pig="' + a.brille[0] + '"]'); await pause(80);
      verifie((await lire(page)).brille.length === 0, nom + ' : le pot montré cesse de briller une fois sa goutte versée');
      await toucher(page, '.pot[data-pig="' + a.brille[0] + '"]');
      await attendreAide(page); a = await lire(page);
      verifie(a.brille.length === Object.keys(manquant(d)).length, nom + ' : à la deuxième erreur, tous les bons pots brillent');
      await attendreRetour(page, depart);
      // des touches en rafale sur tous les pots : jamais plus de gouttes que le bocal n'en attend
      await page.evaluate(function () { var ps = document.querySelectorAll('#etagere .pot'); for (var i = 0; i < 30; i++) ps[i % ps.length].click(); });
      await pause(150); verifie((await lire(page)).gouttes <= depart + d.gouttes, nom + ' : 30 touches en rafale ne versent pas plus de ' + d.gouttes + ' gouttes');
      await page.waitForSelector('#aide:not([hidden]), #bravo:not([hidden])', { timeout: 12000 });
      if ((await lire(page)).bravo) { await passer(page); continue; }
      await attendreRetour(page, depart);
      // retour à l'accueil en pleine mission, une goutte encore en l'air
      await toucher(page, '.pot[data-pig="' + Object.keys(manquant(d))[0] + '"]'); await pause(60); await toucher(page, '#maison');
      await pause(2600); verifie((await lire(page)).ecran === 'accueil', nom + ' : retour à l’accueil en pleine mission');
      await toucher(page, '.age[data-age="' + age + '"]'); await pause(400); a = await lire(page);
      verifie(a.ecran === 'labo' && a.rang === r && a.gouttes === depart && !a.aide, nom + ' : on retrouve le même défi, bocal vide, sans jugement fantôme');
      // le doigt glisse hors du pot : pas de goutte
      var boite = await page.locator('.pot').first().boundingBox(), cdp = await page.context().newCDPSession(page);
      var x = boite.x + boite.width / 2, y = boite.y + boite.height / 2;
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: x, y: y }] });
      for (var g = 1; g <= 6; g++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: x + g * 30, y: y - g * 40 }] });
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(300);
      verifie((await lire(page)).gouttes === depart, nom + ' : un doigt qui glisse hors du pot ne verse rien');
    }
    if (o.enfant && age === 4 && r === 1) {
      // rechargement de la page en cours de partie
      await toucher(page, '.pot[data-pig="' + Object.keys(manquant(d))[0] + '"]'); await pause(100);
      await page.reload(); await page.waitForSelector('.age'); await toucher(page, '.age[data-age="' + age + '"]'); await pause(400);
      var apres = await lire(page);
      verifie(apres.ecran === 'labo' && apres.rang === r && apres.nom === e.nom, nom + ' : après un rechargement, on reprend au même défi');
    }
    if (o.enfant && age === 7 && r === 0) {
      await toucher(page, '#valider'); await attendreAide(page);
      verifie(/vide/.test((await lire(page)).aide), nom + ' : « C’est prêt ! » bocal vide → on le dit');
      await toucher(page, '.pot[data-pig="' + e.pots[0] + '"]'); await pause(80); await toucher(page, '#valider'); await pause(120);
      verifie(/il en manque/.test((await lire(page)).aide), nom + ' : pas assez de gouttes → on dit combien il en manque');
      await page.evaluate(function () { var ps = document.querySelectorAll('#etagere .pot'); for (var i = 0; i < 30; i++) ps[i % ps.length].click(); });
      await pause(150); var p = await lire(page);
      verifie(p.gouttes === d.max && /plein/.test(p.aide), nom + ' : 30 touches en rafale s’arrêtent au bocal plein (' + p.gouttes + '/' + d.max + ')');
      await vider7(page);
    }
    if (o.enfant && age === 7 && !d.lumiere && d.aide === 'total') {
      // une mauvaise recette, puis « C’est prêt ! » cinq fois sans rien changer : l'aide n'avance pas, la recette ne se dévoile pas
      var intrus = e.pots.filter(function (k) { return !d.cible[k]; })[0];
      for (var n = 0; n < d.max; n++) await toucher(page, '.pot[data-pig="' + intrus + '"]');
      for (n = 0; n < 5; n++) { await toucher(page, '#valider'); await pause(120); }
      var s1 = await lire(page);
      verifie(!s1.recette && !s1.signes && !s1.bravo, nom + ' : marteler « C’est prêt ! » ne dévoile pas la recette');
      await toucher(page, '.puce[data-pig="' + intrus + '"]'); await pause(60); await toucher(page, '.pot[data-pig="' + Object.keys(d.cible)[0] + '"]'); await pause(60);
      await toucher(page, '#valider'); await pause(150); var s2 = await lire(page);
      verifie(s2.signes > 0 && !s2.recette, nom + ' : deuxième essai différent → des signes + et − sur les pots');
      await toucher(page, '.puce[data-pig="' + intrus + '"]'); await pause(60); await toucher(page, '.pot[data-pig="' + Object.keys(d.cible)[0] + '"]'); await pause(60);
      await toucher(page, '#valider'); await pause(150);
      verifie((await lire(page)).recette, nom + ' : troisième essai différent → la recette s’affiche');
      await vider7(page);
    }
    if (o.enfant && d.lumiere && d.niveaux === 2 && !d.ombres && !d.lumiere.b) {
      await toucher(page, '#valider'); await attendreAide(page);
      verifie(/noir/.test((await lire(page)).aide), nom + ' : lumière, rien d’allumé → « l’écran est tout noir »');
      await toucher(page, '.projo[data-lum="b"]'); await pause(60); await toucher(page, '#valider'); await pause(150);
      verifie(/^Tu as fait du bleu/.test((await lire(page)).aide), nom + ' : lumière, mauvaise couleur → l’aide la nomme');
      await toucher(page, '.projo[data-lum="r"]'); await pause(60); await toucher(page, '#valider'); await pause(150);
      verifie((await lire(page)).brille.length > 0, nom + ' : lumière, deuxième erreur → les projecteurs à changer clignotent');
    }

    await resoudre(page, age, d);
    var b = await lire(page), m = await memoire(page);
    verifie(b.bravo && m && m.ou && m.ou[age] === r + 1, nom + ' défi ' + (r + 1) + ' : réussi et progression enregistrée');
    if (o.enfant && r === 2) {
      // deux appuis coup sur coup sur la flèche : on n'avance que d'un défi
      await page.evaluate(function () { var s = document.querySelector('#suivant'); s.click(); s.click(); }); await pause(300);
      verifie((await lire(page)).rang === r + 1, nom + ' : deux appuis sur « suivant » n’avancent que d’un défi');
    } else if (r < 9) await passer(page);
  }
  return vus;
}
async function finDeSerie(page, age, attendu) {
  await passer(page); await pause(500);
  var f = await page.evaluate(function (age) {
    var p = document.querySelector('#paquet'), album = null; try { album = JSON.parse(localStorage.getItem('cartes-album-' + age) || 'null'); } catch (e) { /* rien */ }
    return { ecran: document.body.dataset.ecran, paquet: !p.hidden, adresse: p.getAttribute('href'), album: album, retour: !!document.querySelector('#fin a[href="../jeux/"]') && document.querySelector('#retour').getAttribute('href') === '../jeux/', taches: document.querySelectorAll('#finPalette span').length };
  }, String(age));
  var jour = new Date(), raison = 'labo-couleurs-' + age + '-' + jour.getFullYear() + '-' + (jour.getMonth() + 1) + '-' + jour.getDate();
  verifie(f.ecran === 'fin' && f.taches === 10 && f.retour, age + ' ans : écran de fin, 10 couleurs, liens de retour vers ../jeux/');
  if (attendu) verifie(f.paquet && /cartes\/index\.html\?age=/.test(f.adresse) && f.album && f.album.recus && f.album.recus[raison] === 1 && f.album.paquets >= 1, age + ' ans : paquet de cartes donné (raison « ' + raison + ' », lien ' + f.adresse + ')');
  else verifie(!f.paquet && f.album && f.album.paquets === 1, age + ' ans : pas de second paquet le même jour');
  var m = await memoire(page);
  verifie(m && m.ou[age] === 0 && m.tour && m.tour[age] >= 1, age + ' ans : série remise à zéro, tour suivant noté');
}
async function jouerTout(nav, base) {
  for (var age of [4, 7]) {
    titre('Jouer la série des ' + age + ' ans (1180×820, animations normales), puis la rejouer');
    var x = await ouvrir(nav, { taille: [1180, 820] }), page = x.page;
    await page.goto(base); await page.waitForSelector('.age');
    await toucher(page, '.age[data-age="' + age + '"]'); await pause(500);
    var un = await jouerSerie(page, age, { enfant: true, tour: 0 });
    if (un) {
      await finDeSerie(page, age, true);
      // rejouer : la série suivante est mélangée ; on la joue vite (animations réduites) pour prouver que toutes ses formes se réussissent
      await page.emulateMedia({ reducedMotion: 'reduce' });
      await toucher(page, '#rejouer'); await pause(400);
      var deux = await jouerSerie(page, age, { enfant: false, tour: 1 });
      if (deux) {
        await finDeSerie(page, age, false);
        verifie(un.join('|') !== deux.join('|'), age + ' ans : la deuxième série ne répète pas la première à l’identique');
        console.log('  série 1 : ' + un.join(', ')); console.log('  série 2 : ' + deux.join(', '));
      }
      // quitter sur la dernière carte de réussite, revenir : on arrive à la fête, pas au premier défi
      await page.goto(base + '?age=' + age + '&defi=10'); await pause(400);
      await resoudre(page, age, await defiCourant(page, age)); await page.goto(base); await page.waitForSelector('.age');
      await toucher(page, '.age[data-age="' + age + '"]'); await pause(500);
      verifie((await lire(page)).ecran === 'fin', age + ' ans : page fermée sur la dernière réussite → on retrouve l’écran de fin');
    }
    await fermer(x, 'série ' + age + ' ans');
  }
}

/* ───────────── 2. tous les écrans, aux cinq tailles ───────────── */
function mesurer() {
  var vw = window.innerWidth, vh = window.innerHeight, out = [];
  function visible(e) { if (e.closest('[hidden]')) return false; var s = getComputedStyle(e); if (s.visibility === 'hidden' || s.display === 'none' || +s.opacity === 0) return false; var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; }
  function nomDe(e) { return (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.className && e.className.baseVal === undefined ? '.' + String(e.className).trim().split(/\s+/).join('.') : '')) + (e.dataset && (e.dataset.pig || e.dataset.lum) ? '[' + (e.dataset.pig || e.dataset.lum) + ']' : ''); }
  [].forEach.call(document.querySelectorAll('button, a, [role=button]'), function (e) {
    if (!visible(e)) return; var r = e.getBoundingClientRect();
    if (r.width < 43.5 || r.height < 43.5) out.push('cible de ' + Math.round(r.width) + '×' + Math.round(r.height) + ' px : ' + nomDe(e));
  });
  [].forEach.call(document.querySelectorAll('#barre *, main *, #bravo *, #galerie *, #annonce'), function (e) {
    if (!visible(e) || e.closest('svg') || e.closest('#heros') || e.closest('#fond')) return;
    var r = e.getBoundingClientRect(), s = getComputedStyle(e);
    // ce qui est dans une zone qui défile (la palette quand elle est très garnie, la galerie) n'est pas « hors de l'écran »
    var defile = false; for (var p = e.parentElement; p && p !== document.body; p = p.parentElement) { var o = getComputedStyle(p).overflowY; if ((o === 'auto' || o === 'scroll') && p.scrollHeight > p.clientHeight + 1) defile = true; }
    if (!defile && (r.left < -1 || r.top < -1 || r.right > vw + 1 || r.bottom > vh + 1)) out.push('hors de l’écran : ' + nomDe(e) + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round).join(','));
    if (s.overflowX !== 'visible' || s.overflowY !== 'visible') {
      var auto = /auto|scroll/.test(s.overflowY);
      if (e.scrollWidth > e.clientWidth + 1 || (!auto && e.scrollHeight > e.clientHeight + 2)) out.push('contenu coupé : ' + nomDe(e) + ' ' + e.scrollWidth + '×' + e.scrollHeight + ' dans ' + e.clientWidth + '×' + e.clientHeight);
      if (auto && e.scrollHeight > e.clientHeight + 2 && e.id !== 'dessins' && e.id !== 'palette') out.push('il faut faire défiler : ' + nomDe(e));
    }
  });
  // deux boutons voisins ne doivent pas se marcher dessus
  var parents = [];
  [].forEach.call(document.querySelectorAll('button'), function (b) { if (visible(b) && parents.indexOf(b.parentElement) < 0) parents.push(b.parentElement); });
  parents.forEach(function (p) {
    var bs = [].filter.call(p.children, function (c) { return c.tagName === 'BUTTON' && visible(c); }).map(function (c) { return { e: c, r: c.getBoundingClientRect() }; });
    for (var i = 0; i < bs.length; i++) for (var j = i + 1; j < bs.length; j++) {
      var a = bs[i].r, b = bs[j].r;
      if (Math.min(a.right, b.right) - Math.max(a.left, b.left) > 3 && Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top) > 3) out.push('boutons qui se chevauchent : ' + nomDe(bs[i].e) + ' et ' + nomDe(bs[j].e));
    }
  });
  var d = document.documentElement;
  if (d.scrollWidth > d.clientWidth || d.scrollHeight > d.clientHeight) out.push('la page déborde : ' + d.scrollWidth + '×' + d.scrollHeight + ' pour ' + d.clientWidth + '×' + d.clientHeight);
  // le modèle à imiter doit rester assez grand pour qu'on voie sa couleur
  var modele = document.querySelector('#objet svg, #mini:not([hidden])');
  if (modele && visible(modele)) { var rm = modele.getBoundingClientRect(); if (Math.min(rm.width, rm.height) < 40) out.push('modèle trop petit : ' + Math.round(rm.width) + '×' + Math.round(rm.height)); }
  // la typographie de tout ce qui est écrit à l'écran
  var textes = [], marche = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT), n;
  while ((n = marche.nextNode())) { var t = n.nodeValue; if (!t.trim() || !n.parentElement || /^(SCRIPT|STYLE)$/.test(n.parentElement.tagName) || !visible(n.parentElement)) continue; textes.push(t); }
  textes.forEach(function (t) {
    if (/ [!?;:»]|« /.test(t)) out.push('espace sécable devant une ponctuation double : « ' + t.trim() + ' »');
    if (/undefined|NaN|\[object|null/.test(t)) out.push('texte cassé : « ' + t.trim() + ' »');
  });
  return { soucis: out, textes: textes };
}
var phrases = {};
async function mesure(page, t, nom) {
  await pause(60);
  var m = await page.evaluate(mesurer), dits = await page.evaluate(function () { return (window.__dits || []).slice(); });
  m.textes.concat(dits).forEach(function (x) { phrases[x.replace(/\s+/g, ' ').trim()] = 1; });
  dits.forEach(function (x) { if (/undefined|NaN|\[object|null|<|>/.test(x)) m.soucis.push('phrase dite cassée : « ' + x + ' »'); });
  verifie(!m.soucis.length, t[0] + '×' + t[1] + ' ' + nom + ' : ' + m.soucis.join(' ; '));
  if (CAPTURES) await page.screenshot({ path: path.join(CAPTURES, t[0] + 'x' + t[1] + '-' + nom + '.png') });
}
async function tousLesEcrans(nav, base, t) {
  var x = await ouvrir(nav, { taille: t, calme: true }), page = x.page;
  await page.goto(base); await page.waitForSelector('.age'); await pause(300); await mesure(page, t, 'accueil');
  for (var age of [4, 7]) for (var k = 1; k <= 10; k++) {
    await page.goto(base + '?age=' + age + '&defi=' + k); await page.waitForSelector('#labo:not([hidden])'); await pause(250);
    var d = await defiCourant(page, age), e = await lire(page), nom = age + 'ans-' + (k < 10 ? '0' : '') + k;
    if (!verifie(!!d, t[0] + '×' + t[1] + ' ' + nom + ' : défi reconnu')) continue;
    await mesure(page, t, nom);
    // l'écran d'erreur, avec la bulle d'aide
    if (d.lumiere) { var autre = d.lumiere.b ? 'r' : 'b'; await toucher(page, '.projo[data-lum="' + autre + '"]'); await toucher(page, '#valider'); await attendreAide(page); await mesure(page, t, nom + '-erreur'); await toucher(page, '.projo[data-lum="' + autre + '"]'); if (d.niveaux === 3) await toucher(page, '.projo[data-lum="' + autre + '"]'); }
    else if (age === 4) {
      var faux = e.pots.filter(function (p) { return !d.cible[p]; })[0] || e.pots[0];
      for (var i = 0; i < d.gouttes; i++) await toucher(page, '.pot[data-pig="' + faux + '"]');
      await attendreAide(page); await mesure(page, t, nom + '-erreur'); await attendreRetour(page, totalDe(d.base));
    } else {
      // le pire cas pour la colonne des gouttes : le plus de peintures différentes possible
      for (i = 0; i < d.max; i++) await toucher(page, '.pot[data-pig="' + e.pots[i % e.pots.length] + '"]');
      await toucher(page, '#valider'); await attendreAide(page); await mesure(page, t, nom + '-erreur');
      await toucher(page, '.puce'); await pause(50); await toucher(page, '.pot[data-pig="' + e.pots[0] + '"]'); await toucher(page, '#valider'); await pause(80);
      await toucher(page, '.puce'); await pause(50); await toucher(page, '.pot[data-pig="' + e.pots[0] + '"]'); await toucher(page, '#valider'); await pause(80);
      await mesure(page, t, nom + '-recette'); await vider7(page);
    }
    await resoudre(page, age, d); await pause(200); await mesure(page, t, nom + '-bravo');
    if (k === 10) { await passer(page); await pause(450); await mesure(page, t, age + 'ans-fin'); }
  }
  // l'atelier : peindre au doigt, garder, la galerie, fabriquer une couleur avec les cinq peintures
  await toucher(page, '#finAtelier'); await pause(300);
  var r = await page.locator('#papier').boundingBox(), cdp = await page.context().newCDPSession(page);
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: r.x + r.width * 0.2, y: r.y + r.height * 0.3 }] });
  for (var g = 1; g <= 10; g++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: r.x + r.width * (0.2 + g * 0.05), y: r.y + r.height * (0.3 + g * 0.03) }] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(100);
  // (dans Chromium piloté, le premier toucher qui suit un glissé rapide est avalé comme « arrêt de l'élan » : on le donne à un pinceau)
  await toucher(page, '#pinceaux [data-taille="22"]'); await pause(60);
  var peint = await page.evaluate(function () { var c = document.querySelector('#papier'), p = c.getContext('2d').getImageData(Math.round(c.width * 0.45), Math.round(c.height * 0.45), 1, 1).data; return p[0] < 200 || p[1] < 200 || p[2] < 200; });
  verifie(peint, t[0] + '×' + t[1] + ' atelier : un doigt qui glisse sur la feuille laisse un trait');
  await mesure(page, t, 'atelier');
  await toucher(page, '#sauver'); await pause(450); await mesure(page, t, 'atelier-garde');
  await toucher(page, '#voir'); await pause(200); await mesure(page, t, 'galerie');
  verifie(await page.locator('#dessins li').count() === 1, t[0] + '×' + t[1] + ' galerie : le dessin gardé y est');
  await toucher(page, '#fermer'); await toucher(page, '#annuler'); await pause(80);
  await toucher(page, '#effacer'); await pause(80); await mesure(page, t, 'atelier-effacer');
  await toucher(page, '#fabriquer'); await pause(300); await mesure(page, t, 'libre');
  for (var p of ['rouge', 'rouge', 'jaune', 'bleu', 'bleu', 'bleu', 'blanc', 'noir', 'noir']) await toucher(page, '.pot[data-pig="' + p + '"]');
  await pause(300); await mesure(page, t, 'libre-plein');
  verifie(/plein/.test((await lire(page)).aide), t[0] + '×' + t[1] + ' fabriquer : au-delà de 8 gouttes, « le bocal est plein »');
  await toucher(page, '.puce'); await pause(80); verifie((await lire(page)).gouttes === 7, t[0] + '×' + t[1] + ' fabriquer : toucher une puce enlève une goutte');
  await toucher(page, '#garder'); await pause(400);
  verifie(await page.evaluate(function () { return document.body.dataset.ecran === 'atelier' && document.querySelectorAll('#palette button').length >= 6; }), t[0] + '×' + t[1] + ' fabriquer : la couleur gardée arrive dans la palette');
  await mesure(page, t, 'atelier-palette');
  // tourner la tablette en plein défi : rien ne casse, rien ne déborde
  await page.goto(base + '?age=7&defi=4'); await pause(300);
  for (p of ['rouge', 'bleu', 'blanc', 'noir']) await toucher(page, '.pot[data-pig="' + p + '"]');
  await page.setViewportSize({ width: t[1], height: t[0] }); await pause(350); await mesure(page, [t[1], t[0]], 'tourne');
  await fermer(x, 'écrans ' + t[0] + '×' + t[1]);
}

/* ───────────── 2 bis. la série difficile (9), avec un joueur : quatre séries de suite, donc toutes ses variantes, trois erreurs à chaque défi ───────────── */
var NEUF = require('./ages.js');
async function difficile(nav, base, t) {
  var x = await ouvrir(nav, { taille: t, calme: true, avant: function () { if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: '12' }] })); } }), page = x.page, vues = {};
  await page.goto(base); await page.waitForSelector('.age[data-age="7"]'); await pause(400); await toucher(page, '.age[data-age="7"]'); await pause(300);
  for (var tour = 0; tour < 6; tour++) {
    for (var k = 1; k <= 10; k++) {
      var d = await NEUF.defi(page), nom = '9-' + tour + '-' + (k < 10 ? '0' : '') + k; if (!verifie(!!d && (await lire(page)).rang === k - 1, t.join('×') + ' ' + nom + ' : défi reconnu')) { await fermer(x, 'série difficile'); return; }
      vues[JSON.stringify(d)] = 1; await mesure(page, t, nom);
      if (tour < 2) for (var n = 0; n < 3; n++) if (await NEUF.tromper(page, d, n)) { await pause(100); var e = await lire(page); verifie(e.aide && !e.bravo, nom + ' : une aide après l’erreur ' + (n + 1)); await mesure(page, t, nom + '-erreur' + (n + 1)); }
      await NEUF.resoudre(page, d); await pause(150); await mesure(page, t, nom + '-bravo'); await passer(page);
    }
    await pause(300); var m = await memoire(page); verifie((await lire(page)).ecran === 'fin' && m.tour[9] === tour + 1 && m.ou[9] === 0, nom + ' : la fin, puis une autre série');
    if (!tour) await mesure(page, t, '9-fin'); await toucher(page, '#rejouer'); await pause(300);
  }
  var total = await page.evaluate(function () { return Defis[9].reduce(function (s, d) { return s + Defis.formes(d).length; }, 0); });
  console.log('  ' + t.join('×') + ' : ' + Object.keys(vues).length + ' défis différents joués sur ' + total); await fermer(x, 'série difficile ' + t.join('×'));
}

/* ───────────── 3. les pannes ───────────── */
async function partieCourte(page, base, nom) {
  await page.goto(base); await page.waitForSelector('.age');
  await toucher(page, '.age[data-age="4"]'); await pause(300);
  var d = await defiCourant(page, 4); if (!verifie(!!d, nom + ' : le premier défi s’ouvre')) return;
  await resoudre(page, 4, d); await passer(page);
  await page.goto(base + '?age=7&defi=6'); await pause(300); await resoudre(page, 7, await defiCourant(page, 7)); await passer(page);
  await page.goto(base + '?age=4&defi=10'); await pause(300); await resoudre(page, 4, await defiCourant(page, 4)); await passer(page); await pause(450);
  verifie((await lire(page)).ecran === 'fin', nom + ' : on arrive à l’écran de fin');
}
async function atelierCourt(page) {
  await toucher(page, '#finAtelier'); await pause(250);
  var r = await page.locator('#papier').boundingBox();
  await page.mouse.move(r.x + 30, r.y + 30); await page.mouse.down(); await page.mouse.move(r.x + r.width / 2, r.y + r.height / 2, { steps: 6 }); await page.mouse.up();
  await toucher(page, '#sauver'); await pause(250);
  var annonce = await page.evaluate(function () { var a = document.querySelector('#annonce'); return a ? a.textContent : ''; });
  await toucher(page, '#voir'); await pause(150); await toucher(page, '#fermer');
  await toucher(page, '#fabriquer'); await pause(250); await toucher(page, '.pot[data-pig="rouge"]'); await toucher(page, '.pot[data-pig="blanc"]'); await pause(150); await toucher(page, '#garder'); await pause(300);
  return annonce;
}
async function pannes(nav, base) {
  titre('Les pannes (1024×768)');
  var x, page, nom;

  nom = 'mémoire pleine (setItem lève)';
  x = await ouvrir(nav, { calme: true, avant: function () { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; } }); page = x.page;
  await partieCourte(page, base, nom);
  verifie(/plus de place/.test(await atelierCourt(page)), nom + ' : garder un dessin → « il n’y a plus de place », sans plantage');
  await fermer(x, nom);

  nom = 'mémoire interdite (localStorage lève)';
  x = await ouvrir(nav, { calme: true, avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('interdit', 'SecurityError'); } }); } }); page = x.page;
  await partieCourte(page, base, nom);
  verifie(await page.evaluate(function () { return document.querySelector('#paquet').hidden; }), nom + ' : pas de paquet annoncé quand rien ne peut être gardé');
  await atelierCourt(page); await fermer(x, nom);

  nom = 'sans ../cartes/paquet.js';
  x = await ouvrir(nav, { calme: true, sansPaquet: true }); page = x.page;
  await partieCourte(page, base, nom);
  verifie(await page.evaluate(function () { return !window.Paquet && document.querySelector('#paquet').hidden; }), nom + ' : la fin s’affiche sans bouton de paquet');
  await atelierCourt(page); await fermer(x, nom);

  nom = 'sans synthèse vocale';
  x = await ouvrir(nav, { calme: true, sansFausseVoix: true, avant: function () { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) { delete window.speechSynthesis; } window.SpeechSynthesisUtterance = undefined; } }); page = x.page;
  await partieCourte(page, base, nom);
  await page.goto(base + '?age=4&defi=2'); await pause(250);
  verifie(await page.evaluate(function () { return !window.speechSynthesis && document.querySelector('#redire').hidden && !!document.querySelector('#consigne').textContent; }), nom + ' : le bouton « réécouter » disparaît, la consigne reste écrite');
  await fermer(x, nom);

  nom = 'sans police ni réseau extérieur';
  x = await ouvrir(nav, { calme: true, sansPolice: true }); page = x.page;
  await partieCourte(page, base, nom);
  await mesure(page, [1024, 768], 'fin-sans-police'); await fermer(x, nom);

  nom = 'sauvegarde d’avant (ancien format)';
  var ancien = { son: false, ou: { 4: 3, 7: 6 }, palette: [{ rouge: 1, jaune: 1 }, { bleu: 1, blanc: 1 }, { rouge: 1, jaune: 2, noir: 1 }] };
  var image = 'data:image/jpeg;base64,/9j/4AAQSkZJRgABAQEASABIAAD/2wBDAP//////////////////////////////////////////////////////////////////////////////////////wgALCAABAAEBAREA/8QAFBABAAAAAAAAAAAAAAAAAAAAAP/aAAgBAQABPxA=';
  x = await ouvrir(nav, { calme: true, avant: function (a) { if (!sessionStorage.getItem('pose')) { localStorage.setItem('labo-couleurs', a.mem); localStorage.setItem('labo-couleurs-dessins', a.dessins); sessionStorage.setItem('pose', '1'); } },
    avantArg: { mem: JSON.stringify(ancien), dessins: JSON.stringify([{ d: image, t: 1700000000000 }]) } }); page = x.page;
  await page.goto(base); await page.waitForSelector('.age');
  verifie(await page.getAttribute('#son', 'aria-pressed') === 'true', nom + ' : le son coupé reste coupé');
  await toucher(page, '.age[data-age="4"]'); await pause(300); var e4 = await lire(page);
  verifie(e4.rang === 3 && e4.nom === 'rose', nom + ' : 4 ans reprend au 4ᵉ défi, le même qu’avant (« ' + e4.nom + ' »)');
  await resoudre(page, 4, await defiCourant(page, 4)); await passer(page);
  await toucher(page, '#maison'); await toucher(page, '.age[data-age="7"]'); await pause(300); var e7 = await lire(page);
  verifie(e7.rang === 6 && e7.nom === 'magenta', nom + ' : 7 ans reprend au 7ᵉ défi (« ' + e7.nom + ' »)');
  await toucher(page, '#maison'); await toucher(page, '#versAtelier'); await pause(250);
  verifie(await page.locator('#palette button').count() === 9, nom + ' : la palette retrouve ses 3 couleurs fabriquées, plus celle du défi réussi');
  await toucher(page, '#voir'); await pause(150);
  verifie(await page.locator('#dessins li img').count() === 1, nom + ' : le dessin gardé est toujours dans la galerie');
  var m = await memoire(page);
  verifie(m.son === false && m.ou[4] === 4 && m.ou[7] === 6 && m.palette.length === 4 && JSON.stringify(m.palette[0]) === '{"rouge":1,"jaune":1}', nom + ' : mêmes clés, même format après une nouvelle réussite (' + JSON.stringify(m) + ')');
  await fermer(x, nom);

  for (var abime of ['pas du json {', '{"ou":{"4":-3,"7":99},"palette":[null,5,{"zzz":1},{"rouge":"x"}],"tour":"oups"}', '[]', '{"ou":7,"palette":{"a":1}}']) {
    nom = 'sauvegarde abîmée ' + abime.slice(0, 24);
    x = await ouvrir(nav, { calme: true, avant: function (a) { localStorage.setItem('labo-couleurs', a); localStorage.setItem('labo-couleurs-dessins', '{"pas":"une liste"}'); }, avantArg: abime }); page = x.page;
    await page.goto(base); await page.waitForSelector('.age');
    for (var age of [4, 7]) { await toucher(page, '.age[data-age="' + age + '"]'); await pause(450); var ea = await lire(page); verifie((ea.ecran === 'labo' && !!(await defiCourant(page, age))) || ea.ecran === 'fin', nom + ' : ' + age + ' ans s’ouvre quand même'); await toucher(page, '#maison'); }
    await toucher(page, '#versAtelier'); await pause(200); verifie(await page.locator('#palette button').count() >= 5, nom + ' : l’atelier s’ouvre avec ses cinq peintures');
    await fermer(x, nom);
  }

  // un enfant qui tape partout, très vite, pendant longtemps
  nom = 'touches au hasard';
  x = await ouvrir(nav, { calme: true }); page = x.page;
  await page.goto(base); await page.waitForSelector('.age');
  var graine = 12345;
  for (var i = 0; i < 400; i++) {
    graine = (graine * 1103515245 + 12345) & 0x7fffffff;
    await page.evaluate(function (g) {
      var bs = [].filter.call(document.querySelectorAll('button'), function (b) { return !b.closest('[hidden]') && b.getBoundingClientRect().width > 0 && !b.disabled; });
      if (bs.length) bs[g % bs.length].click();
    }, graine >> 8);
    if (i % 5 === 0) await pause(30);
  }
  await pause(800); await fermer(x, nom);
}

/* ───────────── 4. la fluidité, processeur ralenti ───────────── */
function sondes() {
  window.__perf = { longues: [], jouable: 0 };
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { window.__perf.longues.push(Math.round(e.duration)); }); }).observe({ entryTypes: ['longtask'] }); } catch (e) { /* pas de mesure */ }
  // le premier écran est jouable quand les boutons d'âge et Léon sont dessinés : on attend deux images après leur arrivée
  (function guet() {
    if (document.querySelector('#heros svg') && document.querySelector('.age')) requestAnimationFrame(function () { requestAnimationFrame(function () { window.__perf.jouable = performance.now(); }); });
    else requestAnimationFrame(guet);
  })();
  window.__images = function (ms) {
    return new Promise(function (fin) {
      var d = [], t0 = performance.now(), avant = t0;
      (function f() { var t = performance.now(); d.push(t - avant); avant = t; if (t - t0 < ms) requestAnimationFrame(f); else { d.shift(); var n = d.length; d.sort(function (a, b) { return a - b; }); fin({ ips: Math.round(n * 10000 / (t - t0)) / 10, pire: Math.round(d[n - 1] || 0), p95: Math.round(d[Math.floor(n * 0.95)] || 0) }); } })();
    });
  };
  // délai entre le doigt posé et la deuxième image qui suit le premier changement de la page (ce que l'enfant voit bouger)
  window.__delai = function (sel) {
    return new Promise(function (fin) {
      var t0 = 0; document.addEventListener('touchstart', function (e) { t0 = e.timeStamp; }, { capture: true, once: true, passive: true });
      var mo = new MutationObserver(function () { if (!t0) return; mo.disconnect(); requestAnimationFrame(function () { requestAnimationFrame(function () { fin(Math.round(performance.now() - t0)); }); }); });
      mo.observe(document.querySelector(sel), { attributes: true, childList: true, subtree: true, characterData: true });
    });
  };
  window.__delaiTrait = function () {
    return new Promise(function (fin) {
      document.querySelector('#papier').addEventListener('pointerdown', function (e) { var t0 = e.timeStamp; requestAnimationFrame(function () { requestAnimationFrame(function () { fin(Math.round(performance.now() - t0)); }); }); }, { once: true });
    });
  };
}
async function fluidite(nav, base, taux) {
  var x = await ouvrir(nav, { taille: [1180, 820], dense: 2, sansPolice: true, avant: sondes }), page = x.page, cdp = await x.ctx.newCDPSession(page), res = {};
  await cdp.send('Performance.enable'); await cdp.send('Emulation.setCPUThrottlingRate', { rate: taux });
  async function occupe() { var m = (await cdp.send('Performance.getMetrics')).metrics, o = {}; m.forEach(function (v) { o[v.name] = v.value; }); return o; }
  // images par seconde et part du temps où le fil principal travaille, pendant ms millisecondes
  async function scene(nom, ms, avant) {
    var a = await occupe(), t0 = Date.now(), p = page.evaluate(function (ms) { return window.__images(ms); }, ms);
    if (avant) await avant();
    var img = await p, b = await occupe(), mur = (Date.now() - t0) / 1000;
    res[nom + ' — images/s'] = img.ips; res[nom + ' — pire image (ms)'] = img.pire;
    res[nom + ' — fil principal occupé (%)'] = Math.round(100 * (b.TaskDuration - a.TaskDuration) / mur);
    res[nom + ' — dont script (%)'] = Math.round(100 * (b.ScriptDuration - a.ScriptDuration) / mur);
  }
  async function delai(nom, sel, cible) {
    var p = page.evaluate(function (s) { return window.__delai(s); }, sel); await pause(80);
    var r = await page.locator(cible).first().boundingBox(); await page.touchscreen.tap(r.x + r.width / 2, r.y + r.height / 2);
    res[nom] = await p;
  }
  await page.goto(base, { waitUntil: 'load' }); await page.waitForFunction(function () { return window.__perf.jouable > 0; });
  res['premier écran jouable (ms)'] = Math.round(await page.evaluate(function () { return window.__perf.jouable; }));
  res['longues tâches au chargement (nombre / total ms)'] = await page.evaluate(function () { var l = window.__perf.longues; return l.length + ' / ' + l.reduce(function (a, b) { return a + b; }, 0); });
  await pause(1200);
  await scene('accueil au repos', 2000);
  await delai('toucher « 4 ans » → labo affiché (ms)', 'body', '.age[data-age="4"]');
  await pause(2500);
  await scene('labo au repos', 2500);
  await delai('toucher un pot → réaction visible (ms)', '#puces', '.pot[data-pig="rouge"]');
  await scene('goutte, mélange, erreur', 3500, async function () { await pause(150); await toucher(page, '.pot[data-pig="rouge"]'); });
  await pause(4500);
  await scene('réussite : gerbe et carte', 4500, async function () { await toucher(page, '.pot[data-pig="bleu"]'); await pause(150); await toucher(page, '.pot[data-pig="jaune"]'); });
  await page.goto(base + '?age=7&defi=6'); await page.waitForSelector('#ecran'); await pause(2500);
  await scene('lumière au repos', 2500);
  await delai('toucher un projecteur → réaction visible (ms)', '#etagere', '.projo[data-lum="r"]');
  await scene('lumière : projecteurs qui s’allument', 2500, async function () { await toucher(page, '.projo[data-lum="v"]'); await pause(500); await toucher(page, '.projo[data-lum="b"]'); await pause(500); await toucher(page, '.projo[data-lum="b"]'); });
  await toucher(page, '#maison'); await pause(300); await toucher(page, '#versAtelier'); await pause(1200);
  var r = await page.locator('#papier').boundingBox(), pt = page.evaluate(function () { return window.__delaiTrait(); }); await pause(80);
  await scene('atelier : un trait au doigt', 2000, async function () {
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: r.x + 60, y: r.y + 60 }] });
    for (var i = 1; i <= 60; i++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: r.x + 60 + i * 6, y: r.y + 60 + Math.sin(i / 6) * 80 + i * 3 }] }); await pause(12); }
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  });
  res['atelier : doigt posé → point visible (ms)'] = await pt;
  res['longues tâches sur tout le parcours (nombre / total ms / pire ms)'] = await page.evaluate(function () { var l = window.__perf.longues; return l.length + ' / ' + l.reduce(function (a, b) { return a + b; }, 0) + ' / ' + (l.length ? Math.max.apply(null, l) : 0); });
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: 1 });
  await fermer(x, 'fluidité ×' + taux);
  return res;
}
async function mesuresDeFluidite(nav, base) {
  titre('Fluidité (1180×820, écran dense ×2, processeur ralenti ; police extérieure coupée pour ne pas mesurer le réseau)');
  var taux = [4, 6], tout = [];
  for (var t of taux) tout.push(await fluidite(nav, base, t));
  var larg = Math.max.apply(null, Object.keys(tout[0]).map(function (k) { return k.length; }));
  console.log('  ' + 'mesure'.padEnd(larg) + ' | ' + taux.map(function (t) { return ('×' + t).padStart(14); }).join(' | '));
  Object.keys(tout[0]).forEach(function (k) { console.log('  ' + k.padEnd(larg) + ' | ' + tout.map(function (r) { return String(r[k]).padStart(14); }).join(' | ')); });
  // garde-fous larges : au repos, le jeu ne doit presque rien calculer ; en mouvement, il doit rester fluide même ralenti 6 fois.
  // (Chromium sans carte graphique dessine tout avec le processeur, et la machine de test est souvent partagée : les images/s
  // varient d'un essai à l'autre. 20 images/s est un plancher d'alerte, pas un objectif ; on mesure d'ordinaire 30 à 40 ici,
  // et la version d'avant ces réglages donnait 9 à 19 dans les mêmes conditions.)
  var lent = tout[tout.length - 1];
  verifie(lent['labo au repos — dont script (%)'] <= 5 && lent['lumière au repos — dont script (%)'] <= 5, 'au repos (×6), le script occupe ' + lent['labo au repos — dont script (%)'] + ' % (labo) et ' + lent['lumière au repos — dont script (%)'] + ' % (lumière) du temps : au plus 5 % attendu');
  verifie(lent['goutte, mélange, erreur — images/s'] >= 20 && lent['lumière : projecteurs qui s’allument — images/s'] >= 20, 'en mouvement (×6) : ' + lent['goutte, mélange, erreur — images/s'] + ' et ' + lent['lumière : projecteurs qui s’allument — images/s'] + ' images/s, au moins 20 attendu');
  verifie(lent['toucher un pot → réaction visible (ms)'] <= 250 && lent['toucher un projecteur → réaction visible (ms)'] <= 250, 'toucher → réaction (×6) : ' + lent['toucher un pot → réaction visible (ms)'] + ' ms et ' + lent['toucher un projecteur → réaction visible (ms)'] + ' ms, au plus 250 attendu');
}

/* ───────────── tout lancer ───────────── */
(async function () {
  var debut = Date.now(), s = null, base = BASE;
  if (!PERF_SEUL) {
    titre('Les données (verifier.js)');
    var v = child.spawnSync(process.execPath, [path.join(__dirname, '..', 'verifier.js')], { encoding: 'utf8' });
    verifie(v.status === 0, 'verifier.js : ' + (v.stdout || '').trim().split('\n').pop());
    console.log('  ' + (v.stdout || '').trim().split('\n').pop());
  }
  if (!base) { s = await servir(); base = s.base; }
  if (base.slice(-1) !== '/') base += '/';
  console.log('Jeu servi à ' + base);
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var nav = await chromium.launch();
  try {
    if (!PERF_SEUL) {
      await jouerTout(nav, base);
      titre('Tous les écrans aux ' + TAILLES.length + ' tailles (' + TAILLES.map(function (t) { return t.join('×'); }).join(', ') + ')');
      await Promise.all(TAILLES.map(function (t) { return tousLesEcrans(nav, base, t).catch(function (e) { verifie(false, t.join('×') + ' : le parcours s’est arrêté — ' + String(e.message).split('\n')[0]); }); }));
      console.log('  ' + Object.keys(phrases).length + ' textes différents relus (écrits ou dits)');
      titre('La série difficile aux ' + TAILLES.length + ' tailles');
      await Promise.all(TAILLES.map(function (t) { return difficile(nav, base, t).catch(function (e) { verifie(false, t.join('×') + ' série difficile : ' + String(e.message).split('\n')[0]); }); }));
      await pannes(nav, base);
    }
    if (PERF) await mesuresDeFluidite(nav, base);
  } catch (e) { verifie(false, 'le script s’est arrêté : ' + (e.stack || e)); }
  await nav.close(); if (s) s.serveur.close();
  console.log('\n' + (echecs ? echecs + ' ECHEC(S), ' : '') + reussites + ' vérification(s) réussie(s) en ' + Math.round((Date.now() - debut) / 1000) + ' s.');
  if (option('phrases')) console.log(Object.keys(phrases).sort().join('\n'));
  process.exit(echecs ? 1 : 0);
})();
