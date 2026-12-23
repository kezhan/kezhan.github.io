// Joue réellement tout le jeu dans Chromium avec Playwright : chaque étape des deux âges jusqu'au tampon, avec une
// erreur volontaire par étape, à plusieurs tailles d'écran. Sort en erreur à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8765 &   puis   node jeu-france/outils/jouer.js [dossier des captures]
'use strict';
var chromium = require('playwright').chromium, path = require('path');
var URL = process.env.JEU_URL || 'http://localhost:8765/jeu-france/', DOSSIER = process.argv[2] || '';
var TAILLES = [{ nom: 'tablette', w: 1180, h: 820 }, { nom: 'telephone', w: 390, h: 780 }, { nom: 'telephone-couche', w: 780, h: 390 }];
var soucis = [];
function souci(t) { soucis.push(t); console.log('  !! ' + t); }

async function etat(p) { return p.evaluate(function () { return window.JeuFrance.etat(); }); }
async function toucher(p, e, id) {
  if (e.carte) {
    var q = await p.evaluate(function (i) { return window.JeuFrance.viser(i); }, id);
    var vp = p.viewportSize();
    if (!q || q.x < 0 || q.y < 0 || q.x > vp.width || q.y > vp.height) return souci('cible hors écran : ' + id + ' (' + e.etape + '/' + e.question + ')');
    var dessus = await p.evaluate(function (c) { var el = document.elementFromPoint(c.x, c.y); return !!(el && el.closest('#carte')); }, q);
    if (!dessus) souci('cible cachée par autre chose : ' + id + ' (' + e.etape + '/' + e.question + ')');
    await p.mouse.click(q.x, q.y);
  } else {
    var b = p.locator('#choix [data-id="' + id + '"]');
    var boite = await b.boundingBox();
    if (!boite || boite.width < 40 || boite.height < 36) souci('bouton trop petit : ' + id + ' (' + e.etape + '/' + e.question + ') ' + JSON.stringify(boite));
    await b.click();
  }
}
async function verifierEcran(p, ou) {
  var r = await p.evaluate(function () {
    var d = document.documentElement, o = { large: d.scrollWidth - window.innerWidth, haut: d.scrollHeight - window.innerHeight, dehors: [] };
    Array.prototype.forEach.call(document.querySelectorAll('#barre > *, #panneau > *, #choix button, .cadre, .carton, #carnet, .titre, .age, .tampon'), function (e) {
      if (e.hidden || !e.getClientRects().length) return; var b = e.getBoundingClientRect();
      if (b.right > window.innerWidth + 1 || b.left < -1) o.dehors.push((e.id || e.className) + ' ' + Math.round(b.left) + '..' + Math.round(b.right));
    });
    var pan = document.getElementById('panneau').getBoundingClientRect();
    Array.prototype.forEach.call(document.querySelectorAll('#choix button, #vignette, #aide, #consigne'), function (e) {
      if (!e.getClientRects().length) return; var b = e.getBoundingClientRect();
      if (b.right > pan.right + 1 || b.left < pan.left - 1) o.dehors.push((e.dataset.id || e.id) + ' sort du panneau');
    });
    var cadre = document.getElementById('cadre').getBoundingClientRect(); o.carte = document.body.dataset.ecran === 'jeu' && document.body.dataset.mode === 'carte' ? Math.round(Math.min(cadre.width, cadre.height)) : 999;
    var pn = document.getElementById('panneau'); o.panneau = pn && !pn.hidden && pn.getClientRects().length ? pn.scrollHeight - pn.clientHeight : 0;
    return o;
  });
  if (r.large > 0) souci(ou + ' : débordement horizontal de ' + r.large + ' px');
  if (r.dehors.length) souci(ou + ' : éléments hors écran ' + r.dehors.join(', '));
  if (r.carte < 250) souci(ou + ' : la carte ne fait plus que ' + r.carte + ' px');
  if (r.panneau > 2) souci(ou + ' : le panneau doit défiler de ' + r.panneau + ' px');
}

async function jouerEtape(p, age, i, taille) {
  await p.click('.tampon[data-i="' + i + '"]');
  await p.waitForTimeout(250);
  var e = await etat(p), nom = taille.nom + ' ' + age + ' ans étape ' + (i + 1), erreurFaite = false, tours = 0, vues = {};
  if (DOSSIER && i % 1 === 0) await p.screenshot({ path: path.join(DOSSIER, taille.nom + '-' + age + '-' + (i + 1) + 'a.png') });
  await verifierEcran(p, nom + ' (début)');
  while (tours++ < 400) {
    e = await etat(p);
    if (e.phase === 'fin') break;
    if (e.phase === 'observe') { await p.click('#pret'); continue; }
    if (e.phase === 'lu') { await p.click('#suite'); continue; }
    if (e.phase === 'demo' || e.phase === 'anim') { await p.waitForTimeout(200); continue; }
    if (e.phase === 'quiz') {
      if (!vues[e.question]) { vues[e.question] = 1; await verifierEcran(p, nom + ' question ' + e.question); }
      // une erreur volontaire, à la deuxième question : l'aide doit s'afficher et l'étoile ne doit pas être gagnée
      if (!erreurFaite && Object.keys(vues).length === 2) {
        erreurFaite = true;
        var faux = e.cibles.filter(function (c) { return c !== e.bon; })[0], avant = e.reussies;
        await toucher(p, e, faux); await p.waitForTimeout(250);
        var e2 = await etat(p), aide = await p.evaluate(function () { var a = document.getElementById('aide'); return !a.hidden && a.className === 'aide' && a.textContent.length > 10; });
        if (e2.phase !== 'aide' || !aide) souci(nom + ' : pas d’aide après une erreur (' + e.question + ')');
        if (e2.reussies !== avant) souci(nom + ' : une erreur a compté comme une réussite');
        if (DOSSIER) await p.screenshot({ path: path.join(DOSSIER, taille.nom + '-' + age + '-' + (i + 1) + 'b-aide.png') });
        await verifierEcran(p, nom + ' aide');
        await toucher(p, e2, e2.bon); await p.waitForTimeout(150);
        var e3 = await etat(p);
        if (e3.reussies !== avant) souci(nom + ' : réussir après l’aide a compté comme une réussite du premier coup');
        continue;
      }
      await toucher(p, e, e.bon); await p.waitForTimeout(120);
      if (DOSSIER && Object.keys(vues).length === 1) await p.screenshot({ path: path.join(DOSSIER, taille.nom + '-' + age + '-' + (i + 1) + 'c-juste.png') });
      continue;
    }
    if (e.phase === 'aide') { await toucher(p, e, e.bon); await p.waitForTimeout(120); continue; }
    await p.waitForTimeout(150);
  }
  e = await etat(p);
  if (e.phase !== 'fin') return souci(nom + ' : étape non terminée (' + JSON.stringify(e) + ')');
  if (!erreurFaite) souci(nom + ' : aucune erreur volontaire n’a pu être faite');
  await p.waitForTimeout(700);
  await verifierEcran(p, nom + ' bravo');
  if (DOSSIER) await p.screenshot({ path: path.join(DOSSIER, taille.nom + '-' + age + '-' + (i + 1) + 'd-bravo.png') });
  console.log('  ok  ' + nom + ' (' + tours + ' tours)');
  await p.click('#bravoCarnet'); await p.waitForTimeout(200);
}

(async function () {
  var nav = await chromium.launch();
  for (var t = 0; t < TAILLES.length; t++) {
    var taille = TAILLES[t], ctx = await nav.newContext({ viewport: { width: taille.w, height: taille.h }, hasTouch: true });
    var p = await ctx.newPage();
    p.on('console', function (m) { if (m.type() === 'error' || m.type() === 'warning') souci('console ' + m.type() + ' : ' + m.text()); });
    p.on('pageerror', function (err) { souci('erreur de page : ' + err.message); });
    p.on('requestfailed', function (r) { if (!/fonts\.g/.test(r.url())) souci('requête ratée : ' + r.url()); });
    await p.addInitScript(function () { try { if (!localStorage.getItem('france-progres')) localStorage.setItem('france-progres', JSON.stringify({ son: false, 4: {}, 7: {}, paquets: {} })); } catch (e) {} });
    console.log('\n=== ' + taille.nom + ' ' + taille.w + 'x' + taille.h + ' ===');
    await p.goto(URL); await p.waitForTimeout(600);
    await verifierEcran(p, taille.nom + ' accueil');
    if (DOSSIER) await p.screenshot({ path: path.join(DOSSIER, taille.nom + '-accueil.png') });
    for (var a = 0; a < 2; a++) {
      var age = a ? '7' : '4';
      await p.click('.age[data-age="' + age + '"]'); await p.waitForTimeout(250);
      var n = await p.locator('.tampon').count(), fermees = await p.locator('.tampon:disabled').count();
      if (fermees !== n - 1) souci(taille.nom + ' ' + age + ' ans : au départ, ' + fermees + ' étapes fermées sur ' + n);
      await verifierEcran(p, taille.nom + ' carnet ' + age);
      for (var i = 0; i < n; i++) await jouerEtape(p, age, i, taille);
      if (DOSSIER) await p.screenshot({ path: path.join(DOSSIER, taille.nom + '-' + age + '-carnet-fin.png') });
      var faites = await p.locator('.tampon.fait').count();
      if (faites !== n) souci(taille.nom + ' ' + age + ' ans : ' + faites + ' tampons sur ' + n);
      var memo = await p.evaluate(function (ag) { var m = JSON.parse(localStorage.getItem('france-progres')), al = JSON.parse(localStorage.getItem('cartes-album-' + ag) || '{}'); return { faites: Object.keys(m[ag]).length, paquets: al.paquets || 0 }; }, age);
      if (memo.faites !== n) souci(taille.nom + ' ' + age + ' ans : progression gardée ' + memo.faites + '/' + n);
      if (memo.paquets !== n) souci(taille.nom + ' ' + age + ' ans : ' + memo.paquets + ' paquets donnés pour ' + n + ' étapes');
      // rejouer une étape déjà gagnée ne redonne pas de paquet
      await jouerEtape(p, age, 0, taille);
      var apres = await p.evaluate(function (ag) { return (JSON.parse(localStorage.getItem('cartes-album-' + ag) || '{}')).paquets || 0; }, age);
      if (apres !== n) souci(taille.nom + ' ' + age + ' ans : rejouer a redonné un paquet (' + apres + ')');
      await p.reload(); await p.waitForTimeout(400);
      await p.click('.age[data-age="' + age + '"]'); await p.waitForTimeout(200);
      if (await p.locator('.tampon.fait').count() !== n) souci(taille.nom + ' ' + age + ' ans : progression perdue après rechargement');
      await p.click('#changer'); await p.waitForTimeout(200);
    }
    await ctx.close();
  }
  // rien ne doit tourner quand rien ne bouge ; et avec « moins d'animations », le ballon doit arriver quand même
  for (var r = 0; r < 2; r++) {
    var ctx3 = await nav.newContext({ viewport: { width: 1180, height: 820 }, reducedMotion: r ? 'reduce' : 'no-preference' }), p3 = await ctx3.newPage();
    p3.on('pageerror', function (err) { souci('erreur de page : ' + err.message); });
    await p3.addInitScript(function () { try { if (!localStorage.getItem('france-progres')) localStorage.setItem('france-progres', JSON.stringify({ son: false, 4: { a1: 1, a2: 1, a3: 1, a4: 1, a5: 1, a6: 1, a7: 1 }, 7: { b1: 1, b2: 1, b3: 1, b4: 1, b5: 1 }, paquets: {} })); } catch (e) {} });
    console.log('\n=== ' + (r ? 'moins d’animations (prefers-reduced-motion)' : 'repos : aucune animation ne tourne') + ' ===');
    await p3.goto(URL); await p3.waitForTimeout(600);
    var repos = async function (ou) {
      await p3.waitForTimeout(4200);
      var n = await p3.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).length; });
      if (n) souci(ou + ' : ' + n + ' animation(s) tournent encore après 4 s sans rien toucher'); else console.log('  ok  ' + ou + ' : au repos, rien ne tourne');
    };
    await repos('accueil');
    await p3.click('.age[data-age="7"]'); await repos('carnet');
    await p3.click('.tampon[data-i="5"]'); await repos('question');
    var e0 = await etat(p3); await toucher(p3, e0, e0.cibles.filter(function (c) { return c !== e0.bon; })[0]); await repos('aide affichée');
    await p3.click('#versCarnet'); await p3.waitForTimeout(200);
    await jouerEtape(p3, '7', 5, { nom: r ? 'calme' : 'repos' });
    await p3.click('#changer'); await p3.click('.age[data-age="4"]'); await p3.waitForTimeout(200);
    await jouerEtape(p3, '4', 7, { nom: r ? 'calme' : 'repos' });
    await ctx3.close();
  }
  // sans le fichier des cartes (jeu ouvert seul) : le jeu doit marcher quand même
  var ctx2 = await nav.newContext({ viewport: { width: 1180, height: 820 } }), p2 = await ctx2.newPage(), err2 = [];
  p2.on('pageerror', function (err) { err2.push(err.message); });
  await p2.route('**/cartes/paquet.js', function (r) { r.abort(); });
  await p2.goto(URL); await p2.waitForTimeout(500);
  await p2.click('.age[data-age="4"]'); await p2.waitForTimeout(200);
  console.log('\n=== sans cartes/paquet.js ===');
  await jouerEtape(p2, '4', 0, { nom: 'sans-paquet' });
  if (err2.length) souci('sans paquet.js : ' + err2.join(' | '));
  if (await p2.locator('#paquet:not([hidden])').count()) souci('sans paquet.js : un paquet est annoncé');
  await nav.close();
  console.log(soucis.length ? '\n' + soucis.length + ' souci(s).' : '\nTout est joué, aucun souci.');
  process.exit(soucis.length ? 1 : 0);
})();
