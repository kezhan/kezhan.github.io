// Essai commun des âges exacts : le même jeu, avec un joueur de 3, 5, 7, 9 puis 12 ans, aux trois tailles, dans Chromium piloté par Playwright.
//   node outils-jeux/ages.js jeu-tables [--ages=3,9] [--taille=390x844] [--captures=DOSSIER] [--ensemble=4] [--journal]
// Le jeu fournit jeu-…/outils/ages.js : { pret, partie: async (J, age) => {} }, qui entre dans le jeu et joue. J est le joueur de robot.js en plus court :
//   J.page, J.age (l'âge exact), J.taille, J.eval(f, a), J.clic(sel), J.attendre(f, a, quoi), J.controle(nom) (débordements, cibles, textes coupés, capture), J.verifie(ok, texte), J.dit() (paroles entendues), J.pause(ms)
// Partout : aucune erreur de console, et jamais « 4 ans » ni « 7 ans » écrit ou dit à un joueur. Code 1 s'il y a un échec.
'use strict';
var fs = require('fs'), path = require('path'), C = require('./tous.js'), V = require('./voix.js'), option = C.option;
var jeux = process.argv.slice(2).filter(function (a) { return a[0] !== '-'; }).map(function (a) { return a.replace(/\/$/, ''); });
var AGES = (option('ages') || '3,5,7,9,12').split(',').map(Number), CAP = option('captures'), VITE = +option('vitesse') || 5, JOURNAL = process.argv.indexOf('--journal') > 0;
var TAILLES = option('taille') ? [option('taille').split('x').map(Number)] : [[390, 844], [844, 390], [1024, 768]];
var ETIQUETTE = /(^|\D)[47][ \u00a0]ans/, ABIME = /undefined|\bNaN\b|\bnull\b|\[object/;
(async function () {
  var s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port, nav = await require('playwright').chromium.launch(), file = [], echecs = {};
  if (CAP) fs.mkdirSync(CAP, { recursive: true });
  jeux.forEach(function (j) { AGES.forEach(function (a) { TAILLES.forEach(function (t) { file.push({ jeu: j, age: a, t: t }); }); }); });
  async function essai(x) {
    var o = require(path.join(__dirname, '..', x.jeu, 'outils/ages.js')), ou = x.jeu + ' ' + x.age + ' ans ' + x.t.join('x'), debut = Date.now(), fait = [];
    function echec(t) { if (!echecs[t]) { echecs[t] = []; console.log('  ✗ ' + t + '  [' + ou + ']'); } if (echecs[t].indexOf(ou) < 0) echecs[t].push(ou); }
    var ctx = await nav.newContext({ viewport: { width: x.t[0], height: x.t[1] }, deviceScaleFactor: 1, hasTouch: true, isMobile: true }), p = await ctx.newPage(); p.setDefaultTimeout(12000);
    await ctx.route(function (u) { return u.origin !== base; }, function (r) { var u = r.request().url(); if (/fonts\.googleapis\.com/.test(u)) return r.fulfill({ contentType: 'text/css', body: '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(' + base + '/jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}' }); if (/^(data|blob):/.test(u)) return r.continue(); r.abort(); });
    p.on('pageerror', function (e) { echec('exception : ' + String(e.stack || e).split('\n').slice(0, 2).join(' ')); });
    p.on('console', function (m) { if (m.type() === 'error' && !/net::ERR_FAILED/.test(m.text())) echec('console : ' + m.text().slice(0, 160)); });
    var cdp = await ctx.newCDPSession(p); await cdp.send('Animation.enable'); await cdp.send('Animation.setPlaybackRate', { playbackRate: VITE });
    await p.addInitScript(function () { window.PLAN_DIRECT = true; });      // le plan des missions a son robot : joueurs/outils/plan.js
    await p.addInitScript(function (a) { try { if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: String(a), tenue: {} }] })); } catch (e) { /* rien */ } }, x.age);
    // le niveau suit les réussites, vite : un robot de 3 ans qui réussit tout quitterait les missions des 3 ans avant de les avoir toutes jouées. Ici, le jeu lit donc toujours le niveau de départ ;
    // les réussites restent notées. Avec --vivant, le niveau bouge comme pour un enfant.
    if (process.argv.indexOf('--vivant') < 0) await p.addInitScript(function (a) {
      if (sessionStorage.getItem('essai-vivant')) return;
      try { sessionStorage.setItem('joueurs-serie:' + location.pathname.split('/')[1] + ':essai1', a <= 5 ? '4' : '7'); } catch (e) { /* rien */ }      // il garde sa série, comme avec le bouton « Plus difficile »
      var definir = Object.defineProperty; Object.defineProperty = function (o, nom, x) {
        if (o === window && nom === 'Joueurs' && x.get) { var v = x.get(), d = v.difficulte; v.difficulte = function (jeu) { return d.call(v, jeu) === null ? null : a; }; } return definir(o, nom, x);
      };
    }, x.age);
    await p.addInitScript(V.presser, VITE); await p.addInitScript(C.outilsPage); await p.addInitScript(V.fausseVoix); await p.addInitScript(V.regards);
    var J = { page: p, age: x.age, taille: x.t, ou: ou, verifie: function (ok, t) { if (!ok) echec(t); return !!ok; }, eval: function (f, a) { return p.evaluate(f, a); }, note: function (t) { fait.push(t); }, pause: function (ms) { return C.pause(ms / VITE); } };
    J.attendre = async function (f, a, quoi, ms) { try { await p.waitForFunction(f, a, { timeout: ms || 15000, polling: 50 }); } catch (e) { await J.image('blocage'); throw new Error('jamais arrivé : ' + quoi); } };
    J.clic = async function (sel, n) { try { await p.locator(sel).nth(n || 0).click(); } catch (e) { await J.image('blocage'); throw new Error('impossible de toucher ' + sel + ' : ' + String(e.message).split('\n').filter(function (l) { return /intercept|not visible|resolved/.test(l); }).slice(0, 2).join(' ')); } };
    // un essai qui change lui-même le niveau gardé : au prochain chargement, le jeu lit le vrai niveau
    J.vivant = function () { return p.evaluate(function () { sessionStorage.clear(); sessionStorage.setItem('essai-vivant', '1'); }); };
    J.dit = function () { return p.evaluate(function () { return __voix.dit.map(function (d) { return d.texte; }); }); };
    J.image = async function (nom) { if (CAP) await p.screenshot({ path: path.join(CAP, (x.jeu + '-' + x.t.join('x') + '-' + ('0' + x.age).slice(-2) + '-' + nom).replace(/[^\w-]+/g, '_') + '.png') }); };
    J.controle = async function (nom) {
      var l, i; for (i = 0; i < 8; i++) { l = await p.evaluate(function () { var r = __tous.examiner(); return r.graves.concat(r.doutes); }); if (o.tolere) l = l.filter(function (t) { return !o.tolere.test(t); }); if (!l.length) break; await C.pause(150); }
      l.forEach(function (t) { echec(t + ' (' + nom + ')'); }); await J.image(nom);
      var t = await p.evaluate(function () { return document.body.innerText; }); J.verifie(!ETIQUETTE.test(t), 'un âge qui n’est pas le sien est écrit (' + nom + ') : « ' + (/.{0,30}[47][ \u00a0]ans.{0,20}/.exec(t) || [''])[0] + ' »'); J.verifie(!ABIME.test(t), 'texte abîmé (' + nom + ')');
    };
    try {
      await p.goto(base + '/' + x.jeu + '/' + (o.requete ? '?' + o.requete : ''), { waitUntil: 'load' }); await p.waitForFunction(o.pret, null, { polling: 50, timeout: 40000 });      // quatre pages 3D à la fois, sans carte graphique : seule l’ouverture a droit à ce temps
      await o.partie(J, x.age); (await J.dit()).forEach(function (t) { J.verifie(!ETIQUETTE.test(t) && !ABIME.test(t), 'phrase dite : « ' + t.slice(0, 80) + ' »'); if (JOURNAL) console.log('    « ' + t + ' »'); });
    } catch (e) { echec('partie interrompue : ' + String(e.stack || e.message).split('\n').filter(function (l, i) { return !i || /ages\.js/.test(l); }).slice(0, 4).join(' ')); await J.image('arret').catch(function () {}); }
    console.log(ou + ' : ' + fait.join(', ') + ' (' + Math.round((Date.now() - debut) / 1000) + ' s)'); await ctx.close().catch(function () {});
  }
  await Promise.all(Array.from({ length: Math.min(+option('ensemble') || 4, file.length) }, async function () { while (file.length) await essai(file.shift()); }));
  await nav.close(); s.close(); var l = Object.keys(echecs); console.log('\n' + (l.length ? l.map(function (t) { return '✗ ' + t + '  [' + echecs[t].join(', ') + ']'; }).join('\n') + '\n' + l.length + ' ÉCHEC(S)' : 'Tout est bon.')); process.exit(l.length ? 1 : 0);
})();
