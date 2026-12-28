// Contrôle commun de l'annonce à voix haute des points et de l'habit gagnés (joueurs/joueurs.js, « la voix »), dans Chromium piloté par Playwright.
//   node outils-jeux/annonce.js                 tous les jeux
//   node outils-jeux/annonce.js jeu-train       seulement ceux-là      options : --part=1/3   --vitesse=4
// Un joueur de 5 ans, à quatre points de son premier habit, gagne dans chaque jeu pendant qu'une consigne est dite. On attend : la consigne va au bout, puis les points et l'habit
// sont dits une fois ; le bouton du son les fait taire, puis les rend ; un onglet caché reste muet. La voix est la fausse voix de voix.js. Code 1 au moindre écart.
'use strict';
var C = require('./tous.js'), V = require('./voix.js'), option = C.option;
var liste = process.argv.slice(2).filter(function (x) { return x[0] !== '-'; }).map(function (x) { return x.replace(/\/$/, ''); }); if (!liste.length) liste = C.dossiers().filter(function (d) { return /^jeu-/.test(d); });
var part = option('part').split('/').map(Number); if (part[1]) liste = liste.filter(function (_, i) { return i % part[1] === part[0] - 1; });
async function controler(nav, base, jeu) {
  var VITE = +option('vitesse') || (/^jeu-3d-/.test(jeu) ? 2 : 4);      // une scène 3D occupe la machine : moins vite
  var l = [], ctx = await nav.newContext({ viewport: { width: 1024, height: 768 }, hasTouch: true }), p = await ctx.newPage(); function ok(v, t) { if (!v) l.push(t); } p.setDefaultTimeout(20000);
  await ctx.route(function (u) { return u.origin !== base; }, function (r) { return r.abort(); });
  await p.addInitScript(function () { if (localStorage.getItem('joueurs-v1')) return; localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: '5', tenue: {} }] })); localStorage.setItem('joueurs-compte-essai1', JSON.stringify({ report: {}, lignes: [{ n: 1, t: Date.now(), p: 49, q: 'jeu', m: 'x', s: 49 }] })); });
  await p.addInitScript(V.presser, VITE); await p.addInitScript(V.fausseVoix);
  function pause(ms) { return C.pause(ms / VITE); }
  function gains() { return p.evaluate(function () { return __voix.dit.filter(function (d) { return /^(Tu gagnes|Un nouvel habit)/.test(d.texte) && !d.jamais && (d.coupe === undefined); }).map(function (d) { return d.texte; }); }); }
  function gagner() { return p.evaluate(function () { Joueurs.mission(true); }); }
  function bouton() { return p.evaluate(function () { var b = [].filter.call(document.querySelectorAll('button[aria-label$=" le son"]'), function (x) { return x.getClientRects().length; })[0]; if (b) b.click(); return !!b; }); }
  try {
    await p.goto(base + '/' + jeu + '/', { waitUntil: 'load' }); await p.waitForFunction(function () { return window.Joueurs && document.readyState === 'complete'; }); await pause(2500);
    await p.mouse.click(3, 400); ok(await p.evaluate(function () { return Joueurs.sonOuvert(); }), 'le son est ouvert mais la page ne le voit pas');
    await p.evaluate(function () { Joueurs.mission(true); setTimeout(function () { window.__c = new SpeechSynthesisUtterance('Voici la longue consigne du jeu, elle doit être entendue en entier, jusqu’au dernier mot.'); speechSynthesis.speak(__c); }, 1200); });
    await p.waitForFunction(function () { return __voix.dit.some(function (d) { return /habit/.test(d.texte) && d.fini; }); }, null, { polling: 50 }).catch(function () { ok(false, 'rien n’est dit'); });
    var g = await gains(); ok(g.length === 1 && /^Tu gagnes [235] points ! Un nouvel habit pour ton personnage : le nœud papillon !$/.test(g[0]), 'dit : ' + JSON.stringify(g));
    ok(await p.evaluate(function () { return !__voix.dit.some(function (d) { return d.par && /^(Tu gagnes|Un nouvel)/.test(d.par); }); }), 'l’annonce a coupé une phrase'); ok(await p.evaluate(function () { var c = __voix.dit.filter(function (d) { return /^Voici la longue/.test(d.texte); })[0], a = __voix.dit.filter(function (d) { return /^Tu gagnes/.test(d.texte); })[0]; return c && a && (c.coupe !== undefined || a.debut >= c.debut + c.duree); }), 'l’annonce n’attend pas la fin de la consigne');
    // les annonces à 0 point (niveau, bienvenue) et les points perdus s'affichent, avec le total juste, sans rien dire
    var vu = await p.evaluate(function () { function lu() { var m = document.getElementById('joueurs-mot'); return (m.shadowRoot || m).querySelector('p').textContent; } var j = Joueurs.actif(), t = Joueurs.compte(j.id).solde, r = [t]; Joueurs.annoncer(j, 0, 0); r.push(lu()); Joueurs.annoncer(j, 0, 0, 'Niveau supérieur !'); r.push(lu()); Joueurs.annoncer(j, -1, 0); r.push(lu()); return r; });
    ok(vu[1].indexOf(' : ' + vu[0] + ' point') > 0 && vu[2] === 'Niveau supérieur !' && vu[3].indexOf('· ' + vu[0] + ' en tout') > 0, 'annonces affichées : ' + JSON.stringify(vu)); await pause(5000); ok((await gains()).length === g.length, 'parle pour une annonce à 0 point ou des points perdus');
    ok(await bouton(), 'pas de bouton de son visible'); await pause(200); ok(!await p.evaluate(function () { return Joueurs.sonOuvert(); }), 'son coupé, la page ne le voit pas');
    await pause(6000); await gagner(); await pause(5000); ok((await gains()).length === g.length, 'parle alors que le son est coupé');
    await bouton(); await pause(200); ok(await p.evaluate(function () { return Joueurs.sonOuvert(); }), 'son remis, la page ne le voit pas');
    await p.evaluate(function () { Object.defineProperty(document, 'hidden', { configurable: true, get: function () { return true; } }); }); await pause(1500); await gagner(); await pause(5000); ok((await gains()).length === g.length, 'parle dans un onglet caché');
  } catch (e) { ok(false, 'essai impossible : ' + String(e.message).split('\n')[0]); }
  await ctx.close().catch(function () { }); return l;
}
(async function () {
  var s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port, n = 0, file = liste.slice();
  await Promise.all([1, 2, 3].slice(0, file.length).map(async function () {
    var nav = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
    while (file.length) { var j = file.shift(), l = await controler(nav, base, j); if (l.length) n++; console.log((l.length ? '✗ ' : '✓ ') + j + l.map(function (t) { return '\n    ' + t; }).join('')); } await nav.close();
  })); s.close(); console.log('\n' + liste.length + ' jeux, ' + n + ' avec un écart.'); process.exit(n ? 1 : 0);
})();
