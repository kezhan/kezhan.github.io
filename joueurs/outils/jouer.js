#!/usr/bin/env node
// CODE='le code des parents' node joueurs/outils/jouer.js [--captures=DOSSIER] : crée deux joueurs, gagne des points dans un vrai jeu, change de joueur,
// ou, sans le connaître : node joueurs/outils/jouer.js --essai : le serveur d'essai, sur cet ordinateur seulement, donne à parents.js l'empreinte d'un code tiré au hasard. Le fichier du site n'est pas touché.
// --reperes : seulement la comparaison avec les programmes.
// ajoute, enlève et annule des points, vérifie les comptes, efface la mémoire et retrouve les joueurs, sauvegarde et reprend. Trois tailles d'écran à la fois. Code 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), ESSAI = process.argv.indexOf('--essai') >= 0, crypto = require('crypto'), CODE = ESSAI ? crypto.randomBytes(6).toString('hex') : process.env.CODE, D = ((process.argv.filter(function (a) { return /^--captures=/.test(a); })[0]) || '').slice(11), SEUL = process.argv.indexOf('--reperes') >= 0, n = 0, ko = 0;
if (!CODE) { console.error('Il manque CODE, ou --essai.'); process.exit(1); }
var T = { html: 'text/html', js: 'text/javascript', css: 'text/css', woff2: 'font/woff2', jpg: 'image/jpeg', json: 'application/json', svg: 'image/svg+xml', glb: 'model/gltf-binary' };
var srv = http.createServer(function (q, r) { var f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, function (e, b) { if (e) { r.writeHead(404); return r.end(); } if (ESSAI && /joueurs.parents\.js$/.test(f)) b = String(b).replace(/(EMPREINTE = ')[0-9a-f]{64}'/, '$1' + crypto.pbkdf2Sync(CODE, 'jeux:espace-des-parents', 300000, 32, 'sha256').toString('hex') + "'"); r.writeHead(200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(b); }); });
function ok(v, t) { n++; if (!v) { ko++; console.log('✗ ' + t); } }
async function essai(nav, w, h, base) {
  var t = w + 'x' + h + ' : ', c = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: w < 1100, acceptDownloads: true }), p = await c.newPage(), k = 0;
  p.on('pageerror', function (e) { ok(false, t + 'erreur ' + e.message); });
  async function regarder(nom) {
    var m = await p.evaluate(function () { var l = []; if (document.documentElement.scrollWidth > innerWidth + 1) l.push('déborde en largeur'); document.querySelectorAll('button,a,input,select').forEach(function (e) { var r = (e.type === 'checkbox' && e.closest('label') || e).getBoundingClientRect(); if (r.width && (r.height < 43.5 || r.width < 43.5)) l.push('petite cible ' + (e.id || e.textContent)); if (r.width && e.scrollWidth > e.clientWidth + 2 && e.tagName !== 'INPUT' && !e.querySelector('canvas')) l.push('texte coupé ' + (e.id || e.textContent)); }); return l; });
    ok(!m.length, t + nom + ' : ' + m.join(', ')); if (D) await p.screenshot({ path: path.join(D, w + '-' + (++k) + '-' + nom + '.png'), fullPage: true });
  }
  async function creer(nom, i, age) { await p.fill('#nom', nom); await p.click('#persos button:nth-child(' + i + ')'); await p.click('#couleurs button:nth-child(' + i % 6 + ')'); await p.click('#annees [data-age="' + age + '"]'); }
  var solde = function () { return p.textContent('#solde'); };
  await p.goto(base + 'jeux/'); ok(/Qui joue/.test(await p.textContent('.qui-joue')), t + 'invitation au sommaire'); await regarder('sommaire-sans-joueur'); await p.click('.qui-joue');
  await creer('Léo', 1, 5); await regarder('creation'); await p.click('#valider'); ok(/Léo/.test(await p.textContent('#bonjour')) && await solde() === '0', t + 'joueur créé');
  await p.goto(base + 'jeu-metro/'); ok(await p.isVisible('#age4') && await p.isHidden('#age7') && /Jouer/.test(await p.textContent('#age4')) && !/4 ans/.test(await p.textContent('#age4')), t + 'le jeu s’ouvre au niveau du joueur, sans choix d’âge'); await p.evaluate(function () { localStorage.setItem('metro-v1', JSON.stringify({ fait: { 4: [0], 7: [] } })); }); await p.waitForSelector('#joueurs-mot p'); if (D) await p.screenshot({ path: path.join(D, w + '-jeu.png') });
  await p.goto(base + 'joueurs/'); ok(await solde() === '5', t + '5 points gagnés en jouant');
  await p.click('#nouveau'); await creer('Mia', 7, 7); await p.click('#valider'); ok(await solde() === '0' && await p.evaluate(function () { return localStorage.getItem('metro-v1') === null; }), t + 'deuxième joueur neuf');
  await p.click('#liste button:nth-child(1)'); ok(await solde() === '5' && await p.evaluate(function () { return !!localStorage.getItem('metro-v1'); }), t + 'le premier retrouve ses parties');
  await p.goto(base + 'joueurs/parents.html'); await regarder('porte'); await p.fill('#code', 'faux'); await p.click('#entrer'); await p.waitForFunction(function () { return /pas le bon/.test(document.getElementById('message').textContent); }); ok(await p.isHidden('#espace'), t + 'mauvais code refusé');
  await p.fill('#code', CODE); await p.click('#entrer'); await p.waitForSelector('#espace:not([hidden])');
  await p.fill('#nombre', '400'); await p.fill('#motif', 'Coup de main à la maison'); await p.click('#ajouter'); await p.fill('#nombre', '30'); await p.fill('#motif', 'Récompense échangée'); await p.click('#enlever');
  ok(/Compte juste : 5 \+ 400 − 0 − 30 = 375/.test(await p.textContent('#juste')), t + 'comptes : ' + await p.textContent('#juste')); await regarder('comptes');
  await p.click('#lignes tr:nth-child(1) button'); ok(/= 405/.test(await p.textContent('#juste')) && await p.locator('#lignes tr').count() === 4, t + 'retrait annulé, la ligne reste');
  var avant = await p.locator('#lignes tr').count(); await p.fill('#motif', ''); await p.fill('#nombre', '900'); await p.click('#enlever'); ok(await p.isVisible('#manque') && await p.locator('#lignes tr').count() === avant, t + 'une pénalité sans motif est refusée');
  await p.fill('#motif', 'Règle non respectée'); await p.click('#enlever'); ok(await p.isHidden('#manque'), t + 'avec un motif, le refus disparaît'); ok(/Solde : 0/.test(await p.textContent('#message')), t + 'jamais sous zéro'); await p.click('#lignes tr:nth-child(1) button');
  var a = p.waitForEvent('download'); await p.click('#csv'); var csv = fs.readFileSync(await (await a).path(), 'utf8'); ok(csv.split('\r\n').length === 7 && /"Récompense échangée";"";"30";"375"/.test(csv), t + 'tableau CSV');
  a = p.waitForEvent('download'); await p.click('#sauver'); var f = path.join(require('os').tmpdir(), 'sauvegarde-' + process.pid + '-' + w + '.json'); await (await a).saveAs(f);
  await p.goto(base + 'joueurs/'); for (var i = 1; i <= 4; i++) await p.click('#habits button:nth-child(' + i + ')'); await p.waitForFunction(function () { return window.Scene3D && Scene3D.pret() && document.querySelectorAll('img.portrait').length >= 11 && localStorage.getItem('joueurs-image-' + Joueurs.actif().id); }, null, { timeout: 60000 }); await p.waitForTimeout(2500); await regarder('fiche'); ok(await p.locator('#habits [aria-pressed="true"]').count() === 3, t + 'une chose par place');
  await p.waitForFunction(function () { return document.querySelectorAll('#mines img[data-mine]').length === 6; }, null, { timeout: 60000 }).catch(function () { ok(false, t + 'les six visages'); });
  for (var mi of ['joie', 'surprise', 'triste', 'concentre', 'effort', 'calme']) { await p.click('#mines [data-mine="' + mi + '"]'); await p.waitForFunction(function (m) { return Scene3D.etat().humeur === m; }, mi, { timeout: 6000 }).catch(function () { ok(false, t + 'le visage ne montre pas ' + mi); }); await p.waitForTimeout(700); ok((await p.textContent('#signe')).length > 30 && await p.locator('#mines [aria-pressed="true"]').count() === 1, t + 'le signe de ' + mi); if (D) await p.screenshot({ path: path.join(D, w + '-visage-' + mi + '.png') }); }
  await p.goto(base + 'jeux/'); ok(/Léo · 405 points/.test(await p.textContent('.qui-joue')), t + 'pastille'); await regarder('sommaire');
  await p.evaluate(function () { localStorage.clear(); }); await p.goto(base + 'joueurs/'); ok(await solde() === '405' && await p.locator('#liste button').count() === 3, t + 'mémoire effacée : retrouvés par les cookies');
  await p.goto(base + 'joueurs/parents.html'); await p.fill('#code', CODE.toUpperCase()); await p.click('#entrer'); await p.waitForSelector('#espace:not([hidden])'); await p.setInputFiles('#fichier', f); await p.click('#message button:has-text("Remplacer")'); fs.unlinkSync(f); await p.waitForFunction(function () { return /est reprise/.test(document.getElementById('message').textContent); }); ok(await p.locator('#copies tr').count() >= 1, t + 'copies automatiques'); await regarder('sauvegarde');
  ok(await p.locator('#lignes tr').count() === 6 && /= 405/.test(await p.textContent('#juste')) && await p.evaluate(function () { return !!localStorage.getItem('metro-v1'); }), t + 'sauvegarde reprise'); await c.close();
}
// le français que voit le code, même quand la page est montrée dans une autre langue
function lu(p, s) { return p.evaluate(function (x) { return document.querySelector(x).textContent; }, s); }
function TOUS(l) { return l.map(function (e) { return e.textContent; }); }
// l'espace des parents face aux programmes : quatre enfants simulés dans la page, un par message possible
async function reperes(nav, w, h, base) {
  var t = w + 'x' + h + ' repères : ', c = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: w < 1100 }), p = await c.newPage(); p.on('pageerror', function (e) { ok(false, t + 'erreur ' + e.message); });
  await p.goto(base + 'joueurs/parents.html');
  await p.addScriptTag({ url: base + 'jeu-orthographe/mots.js' }); await p.addScriptTag({ url: base + 'jeu-orthographe/exercices.js' });
  await p.evaluate(function () {
    var g = 11; Math.random = function () { g = g * 16807 % 2147483647; return (g - 1) / 2147483646; };
    [['Peu', 7, 7, 8], ['Fragile', 12, 9, 90], ['Pile', 7, 7.1, 60], ['Loin', 7, 99, 150]].forEach(function (x, i) {
      var id = Joueurs.creer({ nom: x[0], perso: 'chat', couleur: Joueurs.COULEURS[i], age: String(x[1]) }).id, a = {}, k, q; Calcul.SAVOIRS.forEach(function (s) { a[s.id] = s.age; });
      for (k = 0; k < x[3]; k++) { q = Calcul.suivante(id); Calcul.repondre(id, q, a[q.savoir] <= x[2], 9000); } Calcul.solder(id);
      Francais.SAVOIRS.forEach(function (s) { a[s.id] = s.age; }); for (k = 0; k < [8, 100, 80, 150][i]; k++) { q = Francais.suivante(id, Exercices.BANQUE); Francais.repondre(id, q, a[q.savoir] <= x[2], 9000); } Francais.solder(id);
    });
  });
  await p.reload(); ok(await p.isHidden('#reperes'), t + 'rien avant le code'); await p.fill('#code', CODE); await p.click('#entrer'); await p.waitForSelector('#espace:not([hidden])');
  for (var x of [['Peu', 'Pas encore assez de réponses pour le dire'], ['Fragile', 'À revoir'], ['Pile', 'Dans les repères de son âge'], ['Loin', 'En avance']]) {
    await p.click('#liste button:has-text("' + x[0] + '")'); var m = await p.locator('#rPays b').evaluateAll(TOUS); ok(m.length === 4 && m[0] === x[1], t + x[0] + ' : ' + m.join(' / ')); ok(/indication, pas une évaluation/.test(await lu(p, '#reperes')), t + 'dit que c’est une indication');
    var mf = await p.locator('#rPaysF b').evaluateAll(TOUS); ok(mf.length === 1 && mf[0] === x[1], t + x[0] + ', français : ' + mf.join(' / ')); ok(await p.locator('#francais tr').count() >= 3 && new RegExp('Ce que ' + x[0] + ' sait en français').test(await lu(p, '#fTitre')), t + x[0] + ' : savoirs de français'); ok(await p.locator('#rFrancais tr').count() > 35, t + 'tableau du français');
    await p.evaluate(function () { document.querySelectorAll('#reperes details').forEach(function (d) { d.open = true; }); });
    var phrases = await p.locator('#rPays p, #rPaysF p').evaluateAll(TOUS); ok(phrases.every(function (y) { return !/…\.|\.\.|, [A-ZÉ]/.test(y); }), t + 'ponctuation : ' + phrases.join(' / '));
    var l = await p.evaluate(function () { var l = []; if (document.documentElement.scrollWidth > innerWidth + 1) l.push('déborde en largeur'); document.querySelectorAll('#reperes *').forEach(function (e) { var r = e.getBoundingClientRect(); if (r.width && r.right > innerWidth + 1) l.push('dépasse ' + e.tagName + ' ' + e.textContent.slice(0, 30)); if (r.width && /^(A|SUMMARY|BUTTON)$/.test(e.tagName) && !e.closest('.sources') && r.height < 43.5) l.push('petite cible ' + e.textContent); }); document.querySelectorAll('#reperes a.jeu').forEach(function (a) { if (!/^\.\.\/[\w-]+\/$/.test(a.getAttribute('href'))) l.push('lien ' + a.href); }); return l; });
    ok(!l.length, t + x[0] + ' : ' + l.slice(0, 5).join(', ')); if (D) await p.locator('#reperes').screenshot({ path: path.join(D, w + '-reperes-' + x[0] + '.png') });
  }
  await c.close();
}
srv.listen(0, async function () {
  var nav = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), b = 'http://localhost:' + srv.address().port + '/';
  await Promise.all([[390, 844], [844, 390], [1024, 768]].map(function (x) { return Promise.all(SEUL ? [reperes(nav, x[0], x[1], b)] : [essai(nav, x[0], x[1], b), reperes(nav, x[0], x[1], b)]).catch(function (e) { ok(false, x + ' ' + e.message.slice(0, 400)); }); }));
  await nav.close(); srv.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
});
