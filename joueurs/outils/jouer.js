#!/usr/bin/env node
// CODE='le code des parents' node joueurs/outils/jouer.js [--captures=DOSSIER] : crée deux joueurs, gagne des points dans un vrai jeu, change de joueur,
// ajoute, enlève et annule des points, vérifie les comptes, efface la mémoire et retrouve les joueurs, sauvegarde et reprend. Trois tailles d'écran à la fois. Code 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), CODE = process.env.CODE, D = ((process.argv.filter(function (a) { return /^--captures=/.test(a); })[0]) || '').slice(11), n = 0, ko = 0;
if (!CODE) { console.error('Il manque CODE.'); process.exit(1); }
var T = { html: 'text/html', js: 'text/javascript', css: 'text/css', woff2: 'font/woff2', jpg: 'image/jpeg', json: 'application/json', svg: 'image/svg+xml', glb: 'model/gltf-binary' };
var srv = http.createServer(function (q, r) { var f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, function (e, b) { if (e) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(b); }); });
function ok(v, t) { n++; if (!v) { ko++; console.log('✗ ' + t); } }
async function essai(nav, w, h, base) {
  var t = w + 'x' + h + ' : ', c = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: w < 1100, acceptDownloads: true }), p = await c.newPage(), k = 0;
  p.on('pageerror', function (e) { ok(false, t + 'erreur ' + e.message); });
  async function regarder(nom) {
    var m = await p.evaluate(function () { var l = []; if (document.documentElement.scrollWidth > innerWidth + 1) l.push('déborde en largeur'); document.querySelectorAll('button,a,input,select').forEach(function (e) { var r = e.getBoundingClientRect(); if (r.width && (r.height < 43.5 || r.width < 43.5)) l.push('petite cible ' + (e.id || e.textContent)); if (r.width && e.scrollWidth > e.clientWidth + 2 && e.tagName !== 'INPUT' && !e.querySelector('canvas')) l.push('texte coupé ' + (e.id || e.textContent)); }); return l; });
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
  await p.fill('#nombre', '900'); await p.click('#enlever'); ok(/Solde : 0/.test(await p.textContent('#message')), t + 'jamais sous zéro'); await p.click('#lignes tr:nth-child(1) button');
  var a = p.waitForEvent('download'); await p.click('#csv'); var csv = fs.readFileSync(await (await a).path(), 'utf8'); ok(csv.split('\r\n').length === 7 && /"Récompense échangée";"";"30";"375"/.test(csv), t + 'tableau CSV');
  a = p.waitForEvent('download'); await p.click('#sauver'); var f = path.join(require('os').tmpdir(), 'sauvegarde-' + process.pid + '-' + w + '.json'); await (await a).saveAs(f);
  await p.goto(base + 'joueurs/'); for (var i = 1; i <= 4; i++) await p.click('#habits button:nth-child(' + i + ')'); await p.waitForFunction(function () { return window.Scene3D && Scene3D.pret() && document.querySelectorAll('img.portrait').length >= 11 && localStorage.getItem('joueurs-image-' + Joueurs.actif().id); }, null, { timeout: 60000 }); await p.waitForTimeout(2500); await regarder('fiche'); ok(await p.locator('#habits [aria-pressed="true"]').count() === 3, t + 'une chose par place');
  await p.goto(base + 'jeux/'); ok(/Léo · 405 points/.test(await p.textContent('.qui-joue')), t + 'pastille'); await regarder('sommaire');
  await p.evaluate(function () { localStorage.clear(); }); await p.goto(base + 'joueurs/'); ok(await solde() === '405' && await p.locator('#liste button').count() === 3, t + 'mémoire effacée : retrouvés par les cookies');
  await p.goto(base + 'joueurs/parents.html'); await p.fill('#code', CODE.toUpperCase()); await p.click('#entrer'); await p.waitForSelector('#espace:not([hidden])'); await p.setInputFiles('#fichier', f); await p.click('#message button:has-text("Remplacer")'); fs.unlinkSync(f);
  ok(await p.locator('#lignes tr').count() === 6 && /= 405/.test(await p.textContent('#juste')) && await p.evaluate(function () { return !!localStorage.getItem('metro-v1'); }), t + 'sauvegarde reprise'); await c.close();
}
srv.listen(0, async function () {
  var nav = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), b = 'http://localhost:' + srv.address().port + '/';
  await Promise.all([[390, 844], [844, 390], [1024, 768]].map(function (x) { return essai(nav, x[0], x[1], b).catch(function (e) { ok(false, x + ' ' + e.message.slice(0, 400)); }); }));
  await nav.close(); srv.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
});
