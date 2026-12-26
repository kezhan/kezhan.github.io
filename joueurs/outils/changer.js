// node joueurs/outils/changer.js [LxH] [dossier de captures] : changer de joueur d'un geste, puis tout sauvegarder, tout reprendre et revenir en arrière.
'use strict';
var pw = require('playwright'), http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '..', '..'), T = (process.argv[2] || '1024x768').split('x').map(Number), D = process.argv[3], faits = 0, rates = 0;
function ok(v, q) { faits++; if (!v) { rates++; console.log('  ✗ ' + q); } }
var TYPES = { js: 'text/javascript', css: 'text/css', html: 'text/html', svg: 'image/svg+xml', json: 'application/json' };
var s = http.createServer(function (q, r) { var f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, function (e, b) { r.writeHead(e ? 404 : 200, { 'content-type': TYPES[f.split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); }); }).listen(0, async function () {
  var base = 'http://127.0.0.1:' + s.address().port + '/', n = await pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), c = await n.newContext({ viewport: { width: T[0], height: T[1] }, hasTouch: true }), p = await c.newPage(); p.on('pageerror', function (e) { ok(false, 'erreur ' + e.message); });
  async function photo(nom) { if (D) await p.screenshot({ path: path.join(D, 'qui-' + nom + '-' + T.join('x') + '.png') }); }
  await p.goto(base + 'joueurs/'); await p.evaluate(function () {
    var a = Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: '7' }), b = Joueurs.creer({ nom: 'Mia', perso: 'lapin', couleur: Joueurs.COULEURS[2], age: '5' }); Joueurs.creer({ nom: 'Noé', perso: 'panda', couleur: Joueurs.COULEURS[3], age: '9' }); Joueurs.choisir(a.id);
    Joueurs.mouvement(a.id, 40, 'plus', 'Essai'); Joueurs.mouvement(b.id, 12, 'plus', 'Essai'); localStorage.setItem('academia.v1', '{"profils":{},"essai":1}'); localStorage.setItem('iam', '{"essai":2}'); localStorage.setItem('metro-v1', '{"fait":{"4":[],"7":[1]}}');
  });
  for (var lieu of ['jeux/', 'jeu-metro/']) {
    await p.goto(base + lieu); await p.waitForTimeout(1800); ok(/Léo/.test(await p.evaluate(function () { return Joueurs.actif().nom; })), lieu + ' : Léo joue');
    await p.click(lieu === 'jeux/' ? '.qui-joue' : '#joueurs-serie .moi'); await p.waitForSelector('#joueurs-qui h2'); await photo(lieu.replace('/', ''));
    ok(await p.locator('#joueurs-qui .g button').count() === 3, lieu + ' : trois visages'); var bord = await p.evaluate(function () { return [].filter.call(document.getElementById('joueurs-qui').shadowRoot.querySelectorAll('button,a'), function (b) { var r = b.getBoundingClientRect(); return r.left < 0 || r.right > innerWidth || r.height < 44; }).length; }); ok(!bord, lieu + ' : boutons entiers');
    await Promise.all([p.waitForNavigation(), p.click('#joueurs-qui .g button:has-text("Mia")')]); ok(p.url() === base + lieu, lieu + ' : on reste sur la page'); await p.waitForTimeout(1500);
    var e = await p.evaluate(function () { return [Joueurs.actif().nom, localStorage.getItem('metro-v1')]; }); ok(e[0] === 'Mia' && !/\[1\]/.test(e[1] || ''), lieu + ' : Mia joue, avec sa partie à elle ' + e);
    await p.click(lieu === 'jeux/' ? '.qui-joue' : '#joueurs-serie .moi'); await p.keyboard.press('Escape'); ok(await p.locator('#joueurs-qui').count() === 0, lieu + ' : Échap ferme');
    await p.click(lieu === 'jeux/' ? '.qui-joue' : '#joueurs-serie .moi'); await Promise.all([p.waitForNavigation(), p.click('#joueurs-qui .g button:has-text("Léo")')]); ok(/\[1\]/.test(await p.evaluate(function () { return localStorage.getItem('metro-v1'); })), lieu + ' : Léo retrouve sa partie');
  }
  await p.click('#joueurs-serie .moi').catch(function () { }); if (await p.locator('#joueurs-qui').count()) { await p.click('#joueurs-qui .g a'); await p.waitForSelector('#formulaire:not([hidden])'); ok(/jeu=jeu-metro/.test(p.url()), 'Nouveau : on crée un joueur, puis retour au jeu'); }
  /* la sauvegarde */
  await p.goto(base + 'joueurs/'); await p.addScriptTag({ url: base + 'joueurs/sauvegarde.js' });
  var r = await p.evaluate(async function () {
    var auto = (await Sauvegarde.historique()).length, l = [], t = JSON.stringify(Sauvegarde.paquet()), avant = {}, i, k, id = Joueurs.liste()[0].id; for (i = 0; i < localStorage.length; i++) { k = localStorage.key(i); avant[k] = localStorage.getItem(k); }
    localStorage.clear(); localStorage.setItem('autre', 'x'); var pris = await Sauvegarde.reprendre(Sauvegarde.lire(t)), idem = Object.keys(avant).every(function (k) { return localStorage.getItem(k) === avant[k]; }) && localStorage.getItem('autre') === null, solde = Joueurs.compte(id).solde;
    Joueurs.mouvement(id, 100, 'plus', 'Après'); await Sauvegarde.noter('jour'); Joueurs.mouvement(id, -90, 'moins', 'Encore après'); var h = await Sauvegarde.historique(); await Sauvegarde.reprendre(h[0]); var retour = Joueurs.compte(id).solde, h2 = await Sauvegarde.historique();
    var vieux = JSON.parse(t); vieux.version = 1; delete vieux.donnees['academia.v1']; await Sauvegarde.reprendre(vieux);
    var J = 864e5, an = [], m = Date.now(); for (i = 0; i < 400; i++) an.push(m - i * J); return { auto: auto, pris: pris, idem: idem, solde: solde, retour: retour, avant: h2[0].quoi, academia: !!localStorage.getItem('academia.v1'), mauvais: [Sauvegarde.lire('{}'), Sauvegarde.lire('abc'), Sauvegarde.lire('{"sorte":"joueurs-sauvegarde","donnees":{}}')].every(function (x) { return x === null; }), tri: Sauvegarde.trier(an, m).length };
  });
  ok(r.auto === 1, 'une copie automatique par jour : ' + r.auto); ok(r.pris && r.idem, 'tout revient, Académia et l’Île aux Mots compris'); ok(r.solde === 40 && r.retour === 140, 'soldes ' + r.solde + ' ' + r.retour); ok(r.avant === 'avant', 'l’état d’avant est rangé'); ok(r.academia, 'une vieille sauvegarde n’efface pas Académia'); ok(r.mauvais, 'mauvais fichiers refusés'); ok(r.tri > 22 && r.tri < 34, 'historique allégé : ' + r.tri + ' copies pour 400 jours');
  await n.close(); s.close(); console.log(faits + ' contrôles, ' + rates + ' échec(s).'); process.exit(rates ? 1 : 0);
});
