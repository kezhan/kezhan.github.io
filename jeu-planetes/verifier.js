// Vérifie « Mission planètes » en y jouant pour de vrai, dans Chromium piloté par Playwright.
//   node jeu-planetes/verifier.js                  (code de sortie 0 si tout est bon ; compter onze minutes environ)
//   node jeu-planetes/verifier.js --captures DOSSIER   (garde en plus une image de chaque écran, à cinq tailles)
// Ce qui est joué : les trente missions (trois séries de dix) jusqu'à la fête, avec la souris, en passant par les vrais boutons ; les erreurs
// d'un enfant (mauvais astre, mauvaise place, bouton martelé, lancer raté) ; le retour à l'accueil et le rechargement en pleine
// partie ; un navigateur sans mémoire, sans voix, sans le fichier des cartes ; la mise en page à cinq tailles d'écran.
// Les lancers eux-mêmes (marges d'angle et de force) sont vérifiés à part, sans navigateur : node jeu-planetes/verifier-lancers.js
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var RACINE = path.join(__dirname, '..'), JEU = '/jeu-planetes/';
var CAPTURES = process.argv.indexOf('--captures') > 0 ? process.argv[process.argv.indexOf('--captures') + 1] : '';
var TAILLES = [[1180, 820], [1024, 768], [820, 1180], [390, 844], [844, 390]];
var ok = true, nbOk = 0;
function dit(bon, txt) { if (bon) nbOk++; else ok = false; console.log((bon ? '  ✓ ' : '  ✗ ') + txt); }

function serveur() {
  var TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'application/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml' };
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]); if (/\/$/.test(p)) p += 'index.html';
      var f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      fs.readFile(f, function (e, d) { if (e) { r.writeHead(404); r.end('absent'); return; } r.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}

// Ce qui cloche dans la mise en page de l'écran affiché : petites cibles, éléments hors de l'écran, page qui déborde en largeur.
function examiner() {
  var W = innerWidth, H = innerHeight, soucis = [];
  function visible(e) { var s = getComputedStyle(e), r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none' && +s.opacity > 0.05 && !e.closest('[hidden]'); }
  // la feuille du journal ouverte couvre la scène : les astres qui bougent encore derrière ne se touchent pas ; la scène elle-même est regardée sans la feuille, à chaque mission et au bravo
  var feuille = document.querySelector('#journal:not([hidden])'); function derriere(e) { return feuille && !feuille.contains(e); }
  function nom(e) { return (e.id ? '#' + e.id : e.className && e.className.baseVal === undefined ? '.' + String(e.className).split(' ')[0] : e.tagName.toLowerCase()) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 24) + ' »'; }
  [].forEach.call(document.querySelectorAll('button, a[href], [role="button"], [role="slider"]'), function (e) {
    if (!visible(e) || e.disabled || derriere(e)) return; var r = e.getBoundingClientRect();
    if (r.width < 43.5 || r.height < 43.5) soucis.push('cible trop petite (' + Math.round(r.width) + '×' + Math.round(r.height) + ') : ' + nom(e));
    if (r.left < -1 || r.right > W + 1) soucis.push('hors de l’écran en largeur : ' + nom(e));
  });
  if (document.documentElement.scrollWidth > W + 1) soucis.push('la page déborde en largeur (' + document.documentElement.scrollWidth + ' > ' + W + ')');
  [].forEach.call(document.querySelectorAll('p, b, span, h1, h2, h3, small'), function (e) {
    if (!visible(e) || !e.textContent.trim() || e.children.length) return; var r = e.getBoundingClientRect();
    if (r.left < -1 || r.right > W + 1) soucis.push('texte coupé : ' + nom(e));
    if (e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).overflow !== 'visible') soucis.push('texte rogné : ' + nom(e));
  });
  return soucis;
}

(async function () {
  var playwright = require('playwright'), srv = await serveur(), URL = 'http://127.0.0.1:' + srv.address().port + JEU;
  var nav = await playwright.chromium.launch(), erreurs = [];
  async function ouvrir(taille, options) {
    options = options || {};
    var ctx = await nav.newContext({ viewport: { width: taille[0], height: taille[1] }, hasTouch: true });
    var p = await ctx.newPage(); await p.addInitScript(function () { window.PLAN_DIRECT = true; });      // le plan des missions a son robot : joueurs/outils/plan.js
    p.on('pageerror', function (e) { erreurs.push(e.message); });
    p.on('console', function (m) { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load resource/.test(m.text())) erreurs.push(m.text()); });
    await p.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });   // la police vient d'ailleurs : on teste avec celle de secours
    if (options.sansCartes) await p.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
    if (options.avant) await p.addInitScript(options.avant, options.arg);
    await p.addInitScript(function () {   // on note tout ce que le jeu dit à voix haute
      window.__dit = [];
      if (window.speechSynthesis) { try { window.speechSynthesis.speak = function (u) { window.__dit.push(u.text); }; } catch (e) { } }
    });
    var clic = p.click.bind(p); p.click = function (sel, o) { return clic(sel, Object.assign({ force: true }, o)); };
    await p.goto(URL); return p;
  }
  function etat(p) { return p.evaluate(function () { return window.MissionPlanetes.etat(); }); }
  function sonde(p) { return p.evaluate(function () { return window.MissionPlanetes.sonde(); }); }
  function ecran(p, x, y) { return p.evaluate(function (a) { return window.MissionPlanetes.ecran(a[0], a[1]); }, [x, y]); }
  function detail(p) { return p.evaluate(function () { return document.getElementById('detail').textContent; }); }
  async function attendre(p, f, ms) { var t = Date.now(); while (Date.now() - t < (ms || 9000)) { if (await f()) return true; await p.waitForTimeout(60); } return false; }
  function libre(p, ms) { return attendre(p, async function () { return !(await etat(p)).occupe; }, ms || 9000); }
  async function toucher(p, x, y) { var q = await ecran(p, x, y); await p.mouse.click(q.x, q.y); }
  async function glisser(p, a, b) {   // d'un point de la scène à un autre, comme un doigt
    var A = await ecran(p, a[0], a[1]), B = await ecran(p, b[0], b[1]);
    await p.mouse.move(A.x, A.y); await p.mouse.down();
    for (var k = 1; k <= 6; k++) await p.mouse.move(A.x + (B.x - A.x) * k / 6, A.y + (B.y - A.y) * k / 6);
    await p.mouse.up();
  }
  async function tourner(p, s, de, vers) {   // fait glisser un doigt sur un cercle, de l'angle « de » à l'angle « vers » (degrés à l'écran)
    var n = Math.max(4, Math.ceil(Math.abs(vers - de) / 12)), r = s.rayon, C = s.centre, k, a, q;
    for (k = 0; k <= n; k++) { a = (de + (vers - de) * k / n) * Math.PI / 180; q = await ecran(p, C.x + r * Math.cos(a), C.y + r * Math.sin(a)); await p.mouse.move(q.x, q.y); if (k === 0) await p.mouse.down(); }
    await p.mouse.up();
  }
  function norme(a) { return ((a + 540) % 360) - 180; }

  // Joue la mission affichée jusqu'au bravo. « enfant » : on commence par se tromper comme un enfant.
  async function jouer(p, enfant) {
    var e = await etat(p), s = await sonde(p), notes = [], t0 = Date.now(), i, k, d;
    if (e.type === 'trouve') {
      if (enfant) {
        var faux = s.astres.filter(function (a) { return a.id !== s.cible; })[0];
        await toucher(p, faux.x, faux.y); await toucher(p, faux.x, faux.y);   // deux coups de suite : le second ne doit rien faire
        await attendre(p, async function () { return /^Ça, c’est/.test(await detail(p)); });
        d = await detail(p); notes.push(/^Ça, c’est/.test(d) ? 'mauvais astre nommé : « ' + d + ' »' : 'ERREUR : pas d’aide après un mauvais astre');
        await libre(p);
      }
      var bon = s.astres.filter(function (a) { return a.id === s.cible; })[0];
      await toucher(p, bon.x, bon.y);
    } else if (e.type === 'range') {
      for (i = 0; i < s.objets.length; i++) {
        s = await sonde(p); var o = s.objets.filter(function (x) { return !x.place; })[0]; if (!o) break;
        var but = s.places.filter(function (x) { return x.id === o.id; })[0];
        if (enfant && i === 0) {
          var autre = s.places.filter(function (x) { return x.id !== o.id && !x.plein; })[0];
          await glisser(p, [o.x, o.y], [autre.x, autre.y]);
          await attendre(p, async function () { return /^Presque/.test(await detail(p)); }, 3000);
          d = await detail(p); notes.push(/^Presque/.test(d) ? 'mauvaise place refusée : « ' + d + ' »' : 'ERREUR : mauvaise place acceptée ou sans aide');
          await p.waitForTimeout(500);
          s = await sonde(p); o = s.objets.filter(function (x) { return x.id === o.id; })[0];
          if (o.place) notes.push('ERREUR : l’astre est resté sur une mauvaise place');
          await glisser(p, [o.x, o.y], [o.x + 300, o.y > 400 ? o.y - 20 : o.y + 250]); await p.waitForTimeout(500);   // lâché n'importe où : il revient
          s = await sonde(p); o = s.objets.filter(function (x) { return x.id === o.id; })[0];
        }
        if (enfant && i === 1) { await toucher(p, o.x, o.y); await p.waitForTimeout(120); await toucher(p, but.x, but.y); notes.push('toucher l’astre puis sa place marche aussi'); }
        else await glisser(p, [o.x, o.y], [but.x, but.y]);
        await p.waitForTimeout(420);
      }
    } else if (e.type === 'poussee') {
      if (enfant) {
        await toucher(p, s.boutons.petit[0], s.boutons.petit[1]); await attendre(p, async function () { return /retombée/.test(await detail(p)); }, 12000); d = await detail(p);
        notes.push(/retombée/.test(d) ? 'petite poussée : « ' + d + ' »' : 'ERREUR : petite poussée sans explication'); await libre(p, 12000);
        await toucher(p, s.boutons.grand[0], s.boutons.grand[1]); await attendre(p, async function () { return /Trop fort/.test(await detail(p)); }, 12000); d = await detail(p);
        notes.push(/Trop fort/.test(d) ? 'grande poussée : « ' + d + ' »' : 'ERREUR : grande poussée sans explication'); await libre(p, 12000);
      }
      await toucher(p, s.boutons.moyen[0], s.boutons.moyen[1]);
    } else if (e.type === 'lancer') {
      var viser = async function (angle, force) { var r = angle * Math.PI / 180, L = 62 + force * 150; var q = await ecran(p, s.depart.x + L * Math.cos(r), s.depart.y - L * Math.sin(r)); await p.mouse.move(q.x, q.y); await p.mouse.down(); await p.mouse.move(q.x + 1, q.y); await p.mouse.move(q.x, q.y); await p.mouse.up(); };
      if (enfant) {
        await p.click('#decollage'); await p.click('#decollage'); await p.click('#decollage');   // décollage martelé, sans viser : droit sur la cible, ça rate
        await attendre(p, async function () { return /Oups|filé|revenu/.test(await detail(p)); }, 25000); d = await detail(p);
        notes.push(/Oups|filé|revenu/.test(d) ? 'viser tout droit rate, et c’est expliqué : « ' + d + ' »' : 'ERREUR : le lancer tout droit n’est pas expliqué (« ' + d + ' »)'); await libre(p, 25000);
      }
      await viser(s.aide.angle, s.aide.force); await p.click('#decollage');
    } else if (e.type === 'jour') {
      if (enfant) {
        var b = await p.$$('#scene .tourne'); var bb = await b[0].boundingBox();
        for (k = 0; k < 24; k++) await p.mouse.click(bb.x + bb.width / 2, bb.y + bb.height / 2);   // un tour complet sans s'arrêter
        await p.waitForTimeout(900); var ap = await sonde(p);
        notes.push(ap.etape === 0 ? 'marteler le bouton (un tour complet) ne fait pas gagner' : 'ERREUR : marteler le bouton a validé une étape');
      }
      for (i = 0; i < s.total; i++) {
        s = await sonde(p); if ((await etat(p)).occupe) break;
        var delta = norme(s.but - s.rot);   // rot diminue quand le doigt tourne dans le sens des aiguilles à l'écran
        if (enfant && i === 0) { await tourner(p, s, 200, 200 - norme(s.but + 120 - s.rot)); await p.waitForTimeout(250); s = await sonde(p); if (s.etape !== 0) notes.push('ERREUR : mauvaise heure acceptée'); delta = norme(s.but - s.rot); }
        if (enfant && i === 1) {   // au clavier ou aux boutons, par crans de 15°
          var n = Math.round(delta / 15); await p.focus('#scene .terre-tourne .touche');
          for (k = 0; k < Math.abs(n); k++) await p.keyboard.press(n > 0 ? 'ArrowLeft' : 'ArrowRight');
          notes.push('la Terre tourne aussi au clavier');
        } else await tourner(p, s, 200, 200 - delta);
        await attendre(p, async function () { var x = await sonde(p); return !x || x.etape > i || (await etat(p)).occupe; }, 4000);
      }
    } else if (e.type === 'releve') {
      for (i = 0; i < s.total; i++) {
        s = await sonde(p);
        if (enfant && i < 2) { await p.click('#choix [data-v="' + s.faux[0] + '"]'); await p.waitForTimeout(200); notes.push((await sonde(p)).etape === i && await p.evaluate(function () { return document.getElementById('consigne').className.indexOf('aide') >= 0; }) ? 'erreur expliquée' : 'ERREUR : mauvaise réponse acceptée ou sans aide'); }
        await p.click('#choix [data-v="' + s.bonne + '"]');
        await attendre(p, async function () { var x = await etat(p), y = await sonde(p); return x.suivant || y && y.etape > i && !x.occupe; }, 9000);
      }
    } else if (e.type === 'phases') {
      for (i = 0; i < s.total; i++) {
        s = await sonde(p);
        if (enfant && i === 0) {
          for (k = 0; k < 3; k++) { var a = (s.but + 90 + k * 40) * Math.PI / 180; await glisser(p, [s.lune.x, s.lune.y], [s.centre.x - s.rayon * Math.cos(a), s.centre.y + s.rayon * Math.sin(a)]); s = await sonde(p); }
          await p.waitForTimeout(200); d = await detail(p);
          notes.push(/coup de pouce/.test(d) && s.etape === 0 ? 'trois mauvaises places : le coup de pouce arrive (« ' + d + ' »)' : 'ERREUR : pas de coup de pouce après trois erreurs');
        }
        await glisser(p, [s.lune.x, s.lune.y], [s.ou.x, s.ou.y]);
        await attendre(p, async function () { var x = await sonde(p); return !x || x.etape > i || (await etat(p)).occupe; }, 4000);
      }
    }
    var fini = await attendre(p, async function () { return (await etat(p)).suivant; }, 30000);
    return { fini: fini, notes: notes, duree: Math.round((Date.now() - t0) / 1000), type: e.type };
  }

  async function entrer(p, age) { await p.click('.age[data-age="' + (age === 4 ? 4 : 7) + '"]'); if (age === 9) await p.click('#plusDifficile'); }
  // en parallèle : --serie=4 | 7 | 9 (dix missions, puis on s'arrête), --mise=390x844 (la mise en page à cette taille) ; --debout : téléphone tenu debout
  var SERIE = +(process.argv.join(' ').match(/--serie=(\d)/) || [])[1] || 0, MISE = (process.argv.join(' ').match(/--mise=(\w+)/) || [])[1] || '';
  if (process.argv.indexOf('--debout') > 0) TAILLES[0] = [412, 800];
  var VITE = process.argv.indexOf('--suite') > 0;   // (mise au point) saute la première partie
  /* ---------- 1. les trente missions, par les vrais boutons, avec les erreurs d'un enfant ---------- */
  for (var age of VITE || MISE ? [] : SERIE ? [SERIE] : [4, 7, 9]) {
    console.log('Les dix missions des ' + age + ' ans');
    var p = await ouvrir(TAILLES[0]);
    if (age === 9) { await p.evaluate(function () { localStorage.setItem('planetes-progres', '{"fini7":1}'); }); await p.reload(); }
    await entrer(p, age);
    for (var i = 0; i < 10; i++) {
      await attendre(p, async function () { var e = await etat(p); return e.mission === i && !e.suivant; });
      var titre = await p.evaluate(function () { return document.getElementById('titre').textContent; });
      var r = await jouer(p, true), mal = r.notes.filter(function (n) { return /^ERREUR/.test(n); });
      dit(r.fini && !mal.length, (i + 1) + '. ' + titre + ' (' + r.type + ', ' + r.duree + ' s)' + (r.notes.length ? ' — ' + r.notes.join(' ; ') : ''));
      if (!r.fini) break;
      if (i === 2) {   // quitter après trois missions, puis recharger : on reprend à la quatrième
        await p.click('#maison'); await entrer(p, age); var e1 = await etat(p);
        await p.reload(); await entrer(p, age); var e2 = await etat(p);
        dit(e1.mission === 3 && e2.mission === 3, '   retour à l’accueil, puis rechargement de la page : on reprend à la mission 4, pas au début');
      } else await p.click('#suivant');
    }
    var fin = await p.evaluate(function () { var l = document.getElementById('paquet'); return { ecran: document.body.dataset.ecran, lien: l.hidden ? '' : l.getAttribute('href'), note: document.getElementById('paquetNote').hidden, texte: document.getElementById('finTexte').textContent, dit: window.__dit.length, dernier: window.__dit[window.__dit.length - 1] || '', vus: document.querySelectorAll('#finAstres svg').length }; });
    dit(fin.ecran === 'fin' && /cartes\/.*age=/.test(fin.lien) && fin.lien.indexOf('age=' + (age === 4 ? 4 : 7)) > 0, 'la fête de fin offre un paquet de cartes (Paquet.donner), lien ' + fin.lien);
    dit(fin.dit >= 20 && /Mission accomplie/.test(fin.dernier), 'consignes, aides et bravos sont dits à voix haute (' + fin.dit + ' phrases), la fête aussi');
    dit(fin.vus === (age === 4 ? 6 : 10), 'le journal de bord compte ' + fin.vus + ' autocollants');
    await p.click('#rejouer'); var e3 = await etat(p);
    dit(e3.ecran === 'jeu' && e3.mission === 0, '« Rejouer » repart de la première mission');
    await p.evaluate(function (a) { localStorage.setItem('planetes-progres', JSON.stringify({ 4: 9, 7: 9, 9: 9, fini7: 1 })); }, age); await p.reload(); await entrer(p, age);
    await jouer(p, false); await p.click('#suivant');
    var fin2 = await p.evaluate(function () { return { lien: document.getElementById('paquet').hidden, note: document.getElementById('paquetNote').textContent }; });
    dit(fin2.lien && /déjà dans ton album/.test(fin2.note), 'une deuxième fête le même jour ne redonne pas de paquet, et le dit');
    await p.context().close();
  }

  if (!SERIE && !MISE) {
  /* ---------- 2. variété ---------- */
  console.log('Variété');
  var v = await ouvrir(TAILLES[1]), places = {}, rangs = {};
  for (var k = 0; k < 6; k++) {
    await v.evaluate(function () { localStorage.setItem('planetes-progres', '{}'); }); await v.reload(); await v.click('.age[data-age="4"]');
    var sv = await sonde(v); places[sv.astres.filter(function (a) { return a.id === sv.cible; })[0].x] = 1;
    await v.evaluate(function () { localStorage.setItem('planetes-progres', '{"7":8}'); }); await v.reload(); await v.click('.age[data-age="7"]');
    rangs[(await sonde(v)).objets.map(function (o) { return o.id + Math.round(o.x); }).sort().join()] = 1;
  }
  dit(Object.keys(places).length > 1, 'le Soleil à trouver n’est pas toujours au même endroit (' + Object.keys(places).length + ' places en six parties)');
  dit(Object.keys(rangs).length > 3, 'les huit planètes à ranger sont mélangées autrement à chaque partie (' + Object.keys(rangs).length + ' dispositions en six parties)');
  await v.context().close();

  /* ---------- 3. quitter en pleine action ---------- */
  console.log('Quitter et revenir');
  var q = await ouvrir(TAILLES[1], { avant: function () { try { if (!sessionStorage.getItem('vu')) { sessionStorage.setItem('vu', '1'); localStorage.setItem('planetes-progres', '{"4":3,"7":1}'); } } catch (e) { } } });
  await q.click('.age[data-age="4"]'); var sq = await sonde(q), A0 = await ecran(q, sq.objets[0].x, sq.objets[0].y);
  await q.mouse.move(A0.x, A0.y); await q.mouse.down(); await q.mouse.move(A0.x + 80, A0.y - 90); await q.keyboard.press('Tab');
  await q.evaluate(function () { document.getElementById('maison').click(); }); await q.mouse.up(); await q.click('.age[data-age="4"]');
  var rq = await jouer(q, false); dit(rq.fini, 'retour à l’accueil un astre à la main : la mission reprend et se joue en entier');
  await q.click('#maison'); await q.click('.age[data-age="7"]'); sq = await sonde(q);
  var B0 = await ecran(q, sq.depart.x + 100, sq.depart.y - 60); await q.mouse.move(B0.x, B0.y); await q.mouse.down(); await q.mouse.move(B0.x + 30, B0.y - 30);
  await q.evaluate(function () { document.getElementById('decollage').click(); }); await q.mouse.up(); await q.waitForTimeout(300); await q.reload(); await q.click('.age[data-age="7"]');
  var eq = await etat(q); rq = await jouer(q, false);
  dit(eq.mission === 1 && rq.fini, 'rechargement en plein vol : on retrouve la même mission, qui se joue en entier');
  await q.click('#carnet'); await q.click('#pages button[data-k]'); var fiche = await q.evaluate(function () { return document.getElementById('fiche').textContent; });
  await q.keyboard.press('Escape'); var ferme = await q.evaluate(function () { return document.getElementById('journal').hidden; });
  dit(fiche.length > 30 && ferme, 'le journal de bord s’ouvre en pleine mission, lit une fiche et se referme');
  await q.context().close();

  /* ---------- 4. navigateurs difficiles ---------- */
  console.log('Navigateurs difficiles');
  async function partie(options, nom, verif, nb) {
    var x = await ouvrir(TAILLES[1], options), bon = true; await x.click('.age[data-age="4"]');
    for (var i = (await etat(x)).mission; i < (nb || 10); i++) { await attendre(x, async function () { var e = await etat(x); return e.mission === i && !e.suivant; }); bon = (await jouer(x, false)).fini && bon; if (!bon) break; await x.click('#suivant'); }
    var plus = verif ? await verif(x) : true; dit(bon && plus, nom); await x.context().close();
  }
  var sansPaquet = function (x) { return x.evaluate(function () { return document.body.dataset.ecran === 'fin' && document.getElementById('paquet').hidden; }); };
  await partie({ avant: function () { Storage.prototype.setItem = function () { throw new Error('plein'); }; } }, 'mémoire pleine (setItem refuse) : les dix missions se jouent jusqu’à la fête, sans paquet promis à tort', sansPaquet);
  await partie({ avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } }, 'mémoire interdite (localStorage lève une erreur) : le jeu se joue', null, 3);
  await partie({ avant: function () { try { if (!localStorage.getItem('planetes-journal')) { localStorage.setItem('planetes-journal', '"abc"'); localStorage.setItem('planetes-progres', '{"4":99,"7":"x"}'); } } catch (e) { } } }, 'mémoire abîmée : le jeu repart de la première mission et se joue', function (x) { return x.evaluate(function () { return window.MissionPlanetes.etat().journal >= 2; }); }, 3);
  await partie({ avant: function () { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.SpeechSynthesisUtterance = undefined; } catch (e) { } } }, 'sans voix (speechSynthesis absent) : le jeu se joue', null, 3);
  await partie({ sansCartes: true, avant: function () { try { if (!localStorage.getItem('planetes-progres')) localStorage.setItem('planetes-progres', '{"4":8}'); } catch (e) { } } }, 'sans ../cartes/paquet.js : la fête a lieu, aucun paquet annoncé', function (x) { return x.evaluate(function () { return document.body.dataset.ecran === 'fin' && document.getElementById('paquet').hidden && document.getElementById('paquetNote').hidden; }); });
  var anc = await ouvrir(TAILLES[1], { avant: function () { try { localStorage.setItem('planetes-journal', '{"soleil":1,"terre":1,"mars":1}'); localStorage.setItem('planetes-muet', '1'); } catch (e) { } } });
  var ea = await anc.evaluate(function () { return { n: document.getElementById('compte').textContent, muet: document.getElementById('son').getAttribute('aria-pressed') }; });
  await anc.click('.age[data-age="7"]'); var em = (await etat(anc)).mission;
  dit(ea.n === '3' && ea.muet === 'true' && em === 0, 'le journal et le réglage du son déjà enregistrés sont repris tels quels (3 autocollants, son coupé)');
  await anc.context().close();

  }
  /* ---------- 5. la mise en page, à cinq tailles ---------- */
  if (SERIE || process.argv.indexOf('--sansmise') > 0) TAILLES = []; if (MISE) TAILLES = [MISE.split('x').map(Number)];
  console.log('Mise en page');
  for (var t of TAILLES) {
    var soucis = [], nom = t[0] + 'x' + t[1], n = 0;
    var m = await ouvrir(t, { avant: function () { try { var a = sessionStorage.getItem('aller'); if (a) localStorage.setItem('planetes-progres', a); } catch (e) { } } });
    var voir = async function (quoi) {
      await m.waitForTimeout(450); (await m.evaluate(examiner)).forEach(function (s) { soucis.push(quoi + ' : ' + s); });
      if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); await m.screenshot({ path: path.join(CAPTURES, nom + '-' + (n < 10 ? '0' : '') + n + '-' + quoi.replace(/[^a-z0-9]+/gi, '_') + '.png') }); } n++;
    };
    await voir('accueil');
    for (var a of [4, 7, 9]) for (var j = 0; j < 10; j++) {
      await m.evaluate(function (x) { sessionStorage.setItem('aller', JSON.stringify(x)); }, a === 4 ? { 4: j } : a === 7 ? { 7: j } : { 9: j, fini7: 1 }); await m.reload(); await entrer(m, a);
      await voir(a + ' ans mission ' + (j + 1));
      if (j === 0) { await jouer(m, true); await m.waitForTimeout(1800); await voir(a + ' ans bravo'); await m.click('#carnet'); await m.click('#pages button[data-k]'); await voir(a + ' ans journal'); await m.click('#fermer'); }
      if (j === 9) { await jouer(m, false); await m.click('#suivant'); await m.waitForTimeout(2400); await voir(a + ' ans fete'); }
    }
    dit(!soucis.length, nom + ' : ' + n + ' écrans sans cible trop petite, débordement ni texte coupé' + (soucis.length ? '\n      ' + soucis.filter(function (s, i) { return soucis.indexOf(s) === i; }).slice(0, 40).join('\n      ') : ''));
    await m.context().close();
  }

  dit(!erreurs.length, 'aucune erreur JavaScript pendant toutes ces parties' + (erreurs.length ? ' : ' + erreurs.filter(function (s, i) { return erreurs.indexOf(s) === i; }).slice(0, 6).join(' | ') : ''));
  await nav.close(); srv.close();
  console.log(ok ? '\nTout est bon (' + nbOk + ' vérifications).' : '\nIl reste des défauts.');
  process.exit(ok ? 0 : 1);
})().catch(function (e) { console.error(e); process.exit(1); });
