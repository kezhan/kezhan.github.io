// Essai du premier contact : le sommaire, l'île et les cartes, touchés comme par un parent pressé puis un enfant.
//   node outils-jeux/premier-contact.js                 tout (quatre tailles, trois à la fois)
//   node outils-jeux/premier-contact.js 390x844         une seule taille
//   node outils-jeux/premier-contact.js memoire         seulement la mémoire du navigateur : vide, pleine, refusée, abîmée
//   CAPTURES=dossier                                    garde des captures
// Rien à servir : le script a son serveur. Chaque ligne commence par OK ou ÉCHEC ; code de sortie 1 au moindre ÉCHEC.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), chromium = require('playwright').chromium;
var RACINE = path.join(__dirname, '..'), CAPTURES = process.env.CAPTURES, echecs = 0, U;
var TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'application/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.json': 'application/json', '.jpg': 'image/jpeg', '.png': 'image/png', '.webp': 'image/webp', '.svg': 'image/svg+xml', '.woff2': 'font/woff2', '.gz': 'application/gzip' };
function serveur() {
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var f = path.join(RACINE, decodeURIComponent(q.url.split('?')[0]));
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      if (/[\\/]$/.test(f)) f += 'index.html';
      fs.readFile(f, function (e, d) { r.writeHead(e ? 404 : 200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream' }); r.end(e ? 'absent' : d); });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}
function essayeur(nom) { return function (c, m) { if (!c) echecs++; console.log((c ? 'OK   ' : 'ÉCHEC') + ' [' + nom + '] ' + m); }; }
async function contexte(b, l, h, avant, options) {
  var c = await b.newContext(Object.assign({ viewport: { width: l, height: h }, hasTouch: true, isMobile: true, reducedMotion: 'reduce' }, options));
  await c.addInitScript(function () {      // une voix de papier : on note ce que la page dit
    window.__dit = [];
    window.SpeechSynthesisUtterance = function (t) { this.text = t; };
    Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { speak: function (u) { __dit.push(u.text); }, cancel: function () {}, getVoices: function () { return []; } } });
  });
  if (avant) await c.addInitScript(avant);
  await c.route('**/joueurs/scene.js*', function (r) { return r.abort(); });      // sans carte graphique, le personnage en 3D bloque l'écran dix secondes : ici on vérifie le parcours, pas la 3D
  c.setDefaultTimeout(12000);
  c.erreurs = [];
  c.on('page', function (p) {
    p.on('pageerror', function (e) { c.erreurs.push(p.url() + ' : ' + e.message); });
    p.on('response', function (r) { if (r.status() >= 400) c.erreurs.push(r.status() + ' ' + r.url()); });
  });
  return c;
}
var examen = function () {      // dans la page : débordement, petites cibles, textes coupés
  var petites = [].filter.call(document.querySelectorAll('button, input, a[href]'), function (e) {
    if (!e.getClientRects().length || e.classList.contains('saut') || getComputedStyle(e).display === 'inline') return false;
    var r = e.getBoundingClientRect(); return r.width < 43.5 || r.height < 43.5;
  }).map(function (e) { var r = e.getBoundingClientRect(); return (e.id || e.className || e.textContent).slice(0, 24) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height); });
  var coupes = [].filter.call(document.querySelectorAll('h1, h2, button, a.jeu b, a.jeu span, nav a'), function (e) { return e.getClientRects().length && e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).display !== 'inline'; }).map(function (e) { return e.textContent.slice(0, 30); });
  var barre = document.querySelector('.barre nav'), dessous = barre ? [].filter.call(document.querySelectorAll('main > .jeu > *, .camp > *, .classeur > *'), function (e) { return e.getClientRects().length && e.getBoundingClientRect().top < barre.getBoundingClientRect().bottom - 1; }) : [];
  if (dessous.length) coupes.push(dessous.length + ' morceaux sous la barre');
  return { large: document.scrollingElement.scrollWidth - innerWidth, petites: petites, coupes: coupes };
};
async function regarder(ok, p, nom, taille) {
  if (CAPTURES) await p.screenshot({ path: path.join(CAPTURES, nom + '-' + taille + '.png') });
  var e = await p.evaluate(examen);
  ok(e.large <= 1 && !e.petites.length && !e.coupes.length, nom + ' : rien ne déborde, cibles de 44 px, aucun texte coupé' + (e.large > 1 ? ' — déborde de ' + e.large : '') + (e.petites.length ? ' — petites : ' + e.petites.slice(0, 5).join(' ; ') : '') + (e.coupes.length ? ' — coupés : ' + e.coupes.slice(0, 5).join(' ; ') : ''));
}
var visibles = function (p) { return p.locator('#liste > li:not([hidden])').count(); };
var ilePrete = function (p) { return p.waitForFunction(function () { return window.ileDesJeux && ileDesJeux.etat().images > 2; }, null, { timeout: 60000 }); };

async function parcours(b, l, h) {
  var t = l + 'x' + h, ok = essayeur(t), c = await contexte(b, l, h), p = await c.newPage();
  // le parent : le sommaire à l'âge choisi → un jeu, en un toucher
  await p.goto(U + '/jeux/'); await p.waitForSelector('#terres > li:nth-child(4)');
  ok(await p.locator('#terres [data-ile]').count() === 11 && /qui es-tu/.test(await p.textContent('#bonjour')), 'accueil : quatre terres, onze îles, et l’on demande d’abord qui joue');
  await p.tap('#choisirMoi'); await p.waitForURL(/\/joueurs\//); await p.fill('#nom', 'Essai'); await p.tap('#annees [data-age="8"]'); await p.tap('#valider'); await p.waitForTimeout(400);
  await p.goto(U + '/jeux/'); await p.waitForSelector('#terres > li:nth-child(4)'); ok(/Bonjour Essai/.test(await p.textContent('#bonjour')) && await p.locator('#propose a').count() === 2, 'accueil : le héros salue le joueur et propose un début et l’aventure');
  await regarder(ok, p, 'accueil', t);
  // une île, sa voix, un jeu, et retour sur la même maquette
  await p.tap('[data-ile="village"]'); await p.waitForSelector('#ilot:not([hidden])'); await regarder(ok, p, 'ile-village', t); var m = p.locator('#ilotJeux [data-jeu="jeu-metiers"]'), titre = await m.locator('b').textContent();
  await p.locator('#ilotJeux li', { has: p.locator('[data-jeu="jeu-metiers"]') }).locator('.ecoute').tap(); ok((await p.evaluate(function () { return __dit.join(' '); })).indexOf(titre) >= 0 && /\/jeux\//.test(p.url()), 'le haut-parleur dit « ' + titre + ' » sans ouvrir le jeu');
  await m.tap(); await p.waitForURL(/jeu-metiers/); await p.tap('a[href^="../jeux/"]'); await p.waitForURL(/\/jeux\//); await p.waitForSelector('#ilot:not([hidden])'); await p.waitForTimeout(300);
  ok(await m.evaluate(function (a) { var r = a.getBoundingClientRect(); return r.top > -r.height / 2 && r.bottom < innerHeight + r.height / 2 && document.activeElement === a; }), 'retour d’un jeu : son île se rouvre, sur sa maquette');
  await p.tap('#ilot .retour'); ok(await p.isHidden('#ilot') && /continue/.test(await p.textContent('#bonjour')) && await p.locator('#propose a').first().getAttribute('data-jeu') === 'jeu-metiers', 'puis les îles : le héros propose de continuer ce jeu');
  await p.tap('[data-ile="musique"]'); await p.waitForSelector('#ilot:not([hidden])'); await p.goBack(); await p.waitForSelector('#ilot', { state: 'hidden' }); ok(true, 'le bouton « retour » de la tablette ferme l’île');
  // la recherche
  await p.tap('#chercher'); await p.waitForSelector('#tous:not([hidden])'); ok(await visibles(p) > 85, 'tous les jeux : ' + await visibles(p)); await regarder(ok, p, 'recherche', t);
  await p.fill('.cherche input', 'Épicerie'); ok(await visibles(p) === 1, 'chercher « Épicerie » : ' + await p.locator('.trouve').textContent());
  await p.fill('.cherche input', 'flocons'); ok(await visibles(p) >= 1, 'chercher « flocons » trouve aussi les jeux de Noël');
  await p.fill('.cherche input', 'zzz'); ok(await visibles(p) === 0 && /Aucun/.test(await p.locator('.trouve').textContent()), 'rien de trouvé : la page le dit'); await p.tap('#tous .retour');
  await p.goto(U + '/jeux/noel.html'); await regarder(ok, p, 'noel', t);
  // l'île : un lieu, sa voix, le jeu, et retour au même endroit
  await p.goto(U + '/ile-des-jeux/'); await ilePrete(p);
  await p.evaluate(function () { ileDesJeux.niveau(0, true); ileDesJeux.choisir('metiers'); }); await p.waitForTimeout(700);
  await regarder(ok, p, 'ile', t);
  await p.tap('#etiquette .jouer'); await p.waitForURL(/jeu-metiers/);
  await p.tap('a[href^="../jeux/"]'); await p.waitForURL(/ile-des-jeux/); await ilePrete(p);
  ok(await p.evaluate(function () { return ileDesJeux.etat().lieu; }) === 'metiers', 'parti de l’île : « Jeux » ramène sur l’île, au même lieu');
  await p.locator('#jeu-jeu-robot').scrollIntoViewIfNeeded(); await p.tap('#jeu-jeu-robot'); await p.waitForURL(/jeu-robot/);
  await p.tap('a[href^="../jeux/"]'); await p.waitForURL(/ile-des-jeux\/#jeu-jeu-robot/); await p.waitForFunction(function () { return document.activeElement.id === 'jeu-jeu-robot'; }, null, { timeout: 30000 });
  ok(true, 'parti de la liste de l’île : on retrouve la même tuile');
  ok(!c.erreurs.length, 'aucune erreur ni fichier manquant' + (c.erreurs.length ? ' — ' + c.erreurs.slice(0, 4).join(' ; ') : ''));
  await c.close();
}

// « Qui joue ? » vient avant les cartes : l'essai a son personnage, sauf quand la mémoire refuse d'en garder un (là, on joue sans)
async function personnage(p, age) { return p.evaluate(function (a) { try { localStorage.setItem('cartes-essai', '1'); localStorage.removeItem('cartes-essai'); } catch (e) { return false; } return !!(Joueurs.courant() || Joueurs.creer({ nom: 'Essai', age: a, perso: Joueurs.PERSOS[0][0], couleur: Joueurs.COULEURS[0] })); }, age); }
async function ranger(p) { await p.waitForTimeout(300); for (var k = 0; k < 4 && await p.locator('.paquet').count(); k++) await p.tap('.paquet button.gros'); }      // sans mémoire, chaque page redonne le paquet de départ : on le range, puis on joue
async function cartes(b, l, h) {
  var t = l + 'x' + h, ok = essayeur('cartes ' + t), c = await contexte(b, l, h), p = await c.newPage();
  // un paquet gagné dans un jeu : on l'ouvre, on retrouve la carte, on revient au jeu
  await p.goto(U + '/jeu-metiers/');
  await personnage(p, 4);
  await p.evaluate(function () { var a = document.createElement('a'); a.href = Paquet.donner('4', 'essai'); a.textContent = 'paquet'; a.id = 'essai'; a.style.cssText = 'position:fixed;left:40%;top:40%;z-index:99999;padding:30px;background:#fff'; document.body.appendChild(a); });
  await p.tap('#essai'); await p.waitForURL(/cartes/); await p.waitForSelector('.paquet .carte');
  await regarder(ok, p, 'cartes-paquet', t);
  ok(await p.locator('.paquet .carte').count() === 5 && await p.evaluate(function () { return Album.age(); }) === '4', 'le paquet de départ s’ouvre, dans l’album des 4 ans');
  var dedans = await p.locator('.paquet button.gros').evaluate(function (e) { var r = e.getBoundingClientRect(); return r.bottom <= innerHeight && r.top >= 0; });
  ok(dedans, 'le bouton du paquet est à l’écran');
  await p.tap('.paquet button.gros'); await p.tap('.paquet button.gros');
  ok(!(await p.locator('.paquet').count()) && await p.evaluate(function () { return Object.keys(Album.lire().cartes).length; }) === 6, 'puis le paquet gagné : six cartes dans l’album');
  await regarder(ok, p, 'cartes-album', t);
  await p.locator('.classeur .carte').first().tap(); await p.tap('.fiche .ecoute');
  ok((await p.evaluate(function () { return __dit.length; })) > 0, 'une carte s’ouvre en grand et se dit à voix haute');
  await regarder(ok, p, 'cartes-fiche', t);
  await p.tap('.fiche .fermer');
  await p.tap('.barre nav a[data-page="defi.html"]'); await p.waitForSelector('.choix');
  await regarder(ok, p, 'cartes-defi', t);
  await p.tap('.barre nav a[data-page="paires.html"]'); await p.waitForSelector('.tuile');
  await regarder(ok, p, 'cartes-paires', t);
  await p.tap('.barre .retour'); await p.waitForURL(/jeu-metiers/);
  ok(true, 'la flèche ramène au jeu d’où l’on vient, même après le défi et les paires');
  await p.evaluate(function () { Joueurs.creer({ nom: 'Essai deux', age: 7, perso: Joueurs.PERSOS[1][0], couleur: Joueurs.COULEURS[1] }); });
  await p.goto(U + '/cartes/duel.html?age=7'); await p.waitForSelector('.paquet .carte'); await p.tap('.paquet button.gros'); await p.waitForSelector('.lancer');
  await regarder(ok, p, 'cartes-duel', t);
  // au clavier : une carte s'ouvre avec Entrée, se ferme avec Échap, et le curseur revient sur elle
  await p.goto(U + '/cartes/?age=4'); await p.locator('.classeur .carte').first().focus(); await p.keyboard.press('Enter');
  var ouverte = await p.locator('.fiche').count(); await p.keyboard.press('Escape');
  ok(ouverte === 1 && !(await p.locator('.fiche').count()) && await p.evaluate(function () { return document.activeElement.classList.contains('carte'); }), 'au clavier : Entrée ouvre la carte, Échap la ferme');
  ok(!c.erreurs.length, 'aucune erreur ni fichier manquant' + (c.erreurs.length ? ' — ' + c.erreurs.slice(0, 4).join(' ; ') : ''));
  await c.close();
}

// la mémoire du navigateur dans tous ses états, sur toutes les pages du premier contact
var CLES = ['jeux-derniers', 'jeux-tri', 'jeux-age', 'cartes-album-4', 'cartes-album-7', 'cartes-age', 'ile-des-jeux:muet'];
var refus = function () { ['localStorage', 'sessionStorage'].forEach(function (k) { Object.defineProperty(window, k, { get: function () { throw new DOMException('refusé', 'SecurityError'); } }); }); };
var pleine = function () { Storage.prototype.setItem = function () { throw new DOMException('pleine', 'QuotaExceededError'); }; };
function abimee(v) { return 'if (location.protocol !== "about:") { ' + JSON.stringify(CLES) + '.forEach(function (k) { localStorage.setItem(k, ' + JSON.stringify(v) + '); }); sessionStorage.setItem("jeux-venu-de", ' + JSON.stringify(v) + '); sessionStorage.setItem("ile-des-jeux:lieu", ' + JSON.stringify(v) + '); }'; }
async function memoire(b, nom, avant) {
  var ok = essayeur('mémoire ' + nom), c = await contexte(b, 390, 844, avant), p = await c.newPage();
  await p.goto(U + '/jeux/'); ok(await p.locator('#terres [data-ile]').count() === 11 && await p.locator('#propose a').count() >= 2, 'l’accueil montre ses îles');
  await p.goto(U + '/cartes/'); if (await personnage(p, 6)) await p.reload();
  for (var k = 0; k < 4 && await p.locator('.paquet').count(); k++) await p.tap('.paquet button.gros');
  ok(!(await p.locator('.paquet').count()) && await p.locator('.classeur .carte').count() > 0, 'les paquets s’ouvrent, se referment, et l’album se montre');
  await p.goto(U + '/cartes/paires.html'); await ranger(p); ok(await p.locator('.tuile').count() > 0, 'les paires se jouent');
  await p.goto(U + '/cartes/defi.html'); await ranger(p); await p.waitForSelector('.choix button, .q-place button').catch(function () {}); ok(await p.locator('.choix button').count() === 3 || await p.locator('.q-place button').count() > 0, 'le défi se joue');
  await p.goto(U + '/ile-des-jeux/'); await ilePrete(p); ok(true, 'l’île se dessine');
  ok(!c.erreurs.length, 'aucune erreur' + (c.erreurs.length ? ' — ' + c.erreurs.slice(0, 4).join(' ; ') : ''));
  await c.close();
}

(async function () {
  var s = await serveur(), b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  U = 'http://127.0.0.1:' + s.address().port;
  var quoi = process.argv[2], tailles = [[390, 844], [844, 390], [1180, 820], [820, 1180]].filter(function (x) { return !quoi || quoi === x.join('x'); }), file = [];
  tailles.forEach(function (x) { file.push(function () { return parcours(b, x[0], x[1]); }, function () { return cartes(b, x[0], x[1]); }); });
  if (!quoi || quoi === 'memoire') [['refusée', refus], ['pleine', pleine], ['abîmée (texte)', abimee('{cassé')], ['abîmée (nombre)', abimee('5')], ['abîmée (mauvaise forme)', abimee('{"cartes":[1,"x"],"paquets":"beaucoup","recus":3}')], ['abîmée (null)', abimee('null')]]
    .forEach(function (m) { file.push(function () { return memoire(b, m[0], m[1]); }); });
  await Promise.all([0, 1, 2].map(async function () {      // trois essais à la fois
    while (file.length) { try { await file.shift()(); } catch (e) { echecs++; console.log('ÉCHEC ' + String(e.message).split('\n').slice(0, 3).join(' ')); } }
  }));
  await b.close(); s.close();
  console.log(echecs ? '\n' + echecs + ' ÉCHEC(S)' : '\nTout va bien.');
  process.exit(echecs ? 1 : 0);
})();
