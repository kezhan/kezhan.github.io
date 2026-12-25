// Joue l'entraînement de « La chasse aux mots » au toucher : des enfants de 5, 7 et 10 ans, puis une question de chaque savoir, la plus longue, à chaque taille d'écran.
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   node jeu-orthographe/outils/entrainement.js [dossier des captures]      Code 1 à la moindre anomalie.
'use strict';
var chromium = require('playwright').chromium, path = require('path'), fs = require('fs'), URL = process.env.JEU_URL || 'http://localhost:8811/jeu-orthographe/';
var TAILLES = [[390, 844], [844, 390], [1024, 768]], dossier = process.argv[2] || '', soucis = [];
function souci(t) { if (soucis.indexOf(t) < 0) { soucis.push(t); console.error('  !! ' + t); } }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
if (dossier) fs.mkdirSync(dossier, { recursive: true });
async function photo(p, nom) { if (dossier) { await pause(420); await p.screenshot({ path: path.join(dossier, nom + '.png') }); } }
async function ouvrir(nav, t, age, plus) {
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: 1, hasTouch: true }), p = await ctx.newPage(); p.setDefaultTimeout(6000);
  p.on('pageerror', function (e) { souci('exception : ' + e.message); }); p.on('console', function (m) { if (m.type() === 'error' && !/Failed to load|net::ERR/.test(m.text())) souci('console : ' + m.text()); });
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  await p.addInitScript(function () { window.DITS = []; var S = window.speechSynthesis; if (S) S.speak = function (u) { window.DITS.push(u.text); }; });
  await p.goto(URL); if (age) { await p.evaluate(function (a) { Joueurs.creer({ nom: 'Essai', perso: 'chat', couleur: Joueurs.COULEURS[1], age: String(a) }); }, age); await p.reload(); }
  return p;
}
async function regarder(p, ou) {
  (await p.evaluate(function () {
    var r = [], W = innerWidth, H = innerHeight, z = document.getElementById('zone'); if (document.documentElement.scrollWidth > W + 1) r.push('la page déborde');
    if (z.scrollWidth > z.clientWidth + 2) r.push('la zone déborde en largeur'); if (z.scrollHeight > z.clientHeight + 2) r.push('il faut défiler (' + z.scrollHeight + ' > ' + z.clientHeight + ')');
    [].forEach.call(z.querySelectorAll('.rep'), function (b) { var c = b.getBoundingClientRect(); if (c.width < 44 || c.height < 44) r.push('réponse trop petite : ' + b.dataset.v); if (c.left < 0 || c.right > W || c.top < 0 || c.bottom > H) r.push('réponse hors écran : ' + b.dataset.v); if (!b.classList.contains('indice') && b.scrollWidth > b.clientWidth + 2) r.push('texte coupé : ' + b.dataset.v); });
    var q = document.getElementById('bulle').getBoundingClientRect(); if (q.bottom > H + 1) r.push('la bulle sort de l’écran'); return r;
  })).forEach(function (x) { souci(ou + ' : ' + x); });
}
function etat(p) { return p.evaluate(function () { return Entrainement.etat(); }); }
async function repondre(p, bonne) {      // rend la question
  var e = await etat(p), v = bonne ? e.q.bon : e.q.choix.filter(function (c) { return c !== e.q.bon; })[0]; await p.locator('#zone .rep').nth(e.q.choix.indexOf(v)).tap();
  if (!bonne) { await pause(60); var b = await p.evaluate(function () { return { genre: document.getElementById('bulle').dataset.genre, actifs: document.querySelectorAll('#zone .rep:not(:disabled)').length, suivant: !document.getElementById('suivant').disabled }; }); if (b.genre !== 'aide' || b.actifs !== 1 || b.suivant) souci('erreur mal expliquée : ' + e.q.cle); }
  return e.q;
}
(async function () {
  var nav = await chromium.launch(), p;
  // sans joueur : pas de bouton, et les missions restent là
  p = await ouvrir(nav, TAILLES[0], 0); if (await p.locator('#entrainer').isVisible() || await p.locator('.age:visible').count() !== 2) souci('sans joueur : accueil inattendu'); await p.context().close();
  // des séries entières
  async function serie(i) {
    var age = [5, 7, 10][i], t = TAILLES[i], k, q, p = await ouvrir(nav, t, age); await photo(p, age + '-accueil'); await p.locator('#entrainer').tap(); await pause(100);
    if (await p.evaluate(function () { return !document.getElementById('jeu').hidden; }) !== true) souci('l’entraînement ne s’ouvre pas');
    for (k = 0; k < 10; k++) { await regarder(p, age + ' ans, question ' + (k + 1)); if (k < 3) await photo(p, age + '-q' + (k + 1)); q = await repondre(p, k % 3 !== 1);
      if (k % 3 === 1) { await regarder(p, age + ' ans, explication'); if (k < 5) await photo(p, age + '-erreur'); await p.locator('#zone .rep:not(:disabled)').tap(); }
      if (age === 5 && !(await p.evaluate(function (c) { return DITS.some(function (d) { return d.length > 5; }); }, q.consigne))) souci('5 ans : la consigne n’est pas dite'); if (k === 0) await photo(p, age + '-bravo');
      await p.locator('#suivant').tap(); await pause(40); }
    await photo(p, age + '-fin'); var f = await p.evaluate(function () { var j = Joueurs.actif(), c = Joueurs.compte(j.id); return { bravo: !document.getElementById('bravo').hidden, texte: document.getElementById('bravoTexte').textContent, juste: c.juste, solde: c.solde, lignes: c.lignes.map(function (l) { return l.m; }), missions: localStorage.getItem('chasse-aux-mots') }; });
    if (!f.bravo || !/^7 réponses justes sur 10/.test(f.texte) || !f.juste) souci(age + ' ans : fin de série ' + JSON.stringify(f)); if (/étoile|"\d":\{"/.test(f.missions || '')) souci('l’entraînement écrit dans les missions'); if (f.lignes.some(function (m) { return !/^La chasse aux mots : /.test(m); })) souci('ligne de compte inattendue : ' + f.lignes);
    var sortie = await p.evaluate(function () { var a = document.getElementById('autreJeu'), r = a.getBoundingClientRect(); return { va: a.getAttribute('href') === '../jeux/', vu: r.height >= 44 && r.left >= 0 && r.right <= innerWidth && r.bottom <= innerHeight, dessus: document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2) === a }; }); if (!sortie.va || !sortie.vu || !sortie.dessus) souci(age + ' ans : « Autre jeu » en fin de série ' + JSON.stringify(sortie));
    await p.locator('#continuer').tap(); await pause(60); if ((await etat(p)).n !== 0) souci('« Encore dix » ne repart pas'); await repondre(p, true); await p.locator('#maison').tap(); if (!(await p.locator('#accueil').isVisible())) souci('la maison ne ramène pas à l’accueil');
    // une mission après l'entraînement marche comme avant
    await p.locator('.age:visible').first().tap(); await p.locator('.mission').first().tap(); var c = await p.evaluate(function () { return Chasse.etat(); }); if (c.libre || !c.q) souci('la mission ne s’ouvre plus après un entraînement'); await p.context().close(); console.log('  ' + age + ' ans : ' + f.texte + ' ' + f.lignes.join(' / '));
  }
  // la question la plus longue de chaque savoir, avant et après une erreur
  async function tous(t) {
    var k, p = await ouvrir(nav, t, 9), l = await p.evaluate(function () {
      window.LONGUES = Object.keys(Exercices.BANQUE).map(function (s) { var m = null, n = -1; for (var k = 0; k < 150; k++) { var q = Exercices.BANQUE[s](), w = (q.phrase || '').length + q.choix.join('').length + q.aide.length; if (w > n) { n = w; m = q; } } return [s, m]; });
      Francais.suivante = function () { var x = LONGUES[window.RANG], s = Francais.SAVOIRS.filter(function (y) { return y.id === x[0]; })[0], q = x[1]; q.savoir = s.id; q.nom = s.nom; q.gain = 5; q.petit = s.age < 6.3; return q; }; return LONGUES.map(function (x) { return x[0]; });
    });
    for (k = 0; k < l.length; k++) { await p.evaluate(function (r) { window.RANG = r; if (Chasse.etat().ecran === 'jeu') document.getElementById('maison').click(); document.getElementById('entrainer').click(); }, k); await regarder(p, t.join('x') + ' ' + l[k]); if (dossier) await photo(p, 'tous-' + t.join('x') + '-' + l[k]); await repondre(p, false); await pause(30); await regarder(p, t.join('x') + ' ' + l[k] + ', explication'); if (dossier && k % 6 === 0) await photo(p, 'tous-' + t.join('x') + '-' + l[k] + '-aide'); }
    await p.context().close(); console.log('  ' + t.join('x') + ' : ' + l.length + ' savoirs regardés');
  }
  await Promise.all([0, 1, 2].map(serie).concat(TAILLES.map(tous)));
  await nav.close(); console.log(soucis.length ? soucis.length + ' souci(s).' : 'Tout est bon.'); process.exit(soucis.length ? 1 : 0);
})().catch(function (e) { console.error(e); process.exit(1); });
