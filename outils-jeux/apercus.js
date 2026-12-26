// node outils-jeux/apercus.js jeu-X jeu-Y … : refait l'image de l'accueil d'un jeu (jeux/apercus/X.jpg, 640 × 360), telle que la voit un enfant qui a son personnage : jamais d'âge à l'écran.
'use strict';
var pw = require('playwright'), http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), L = process.argv.slice(2), ko = 0;
var T = { js: 'text/javascript', css: 'text/css', html: 'text/html', svg: 'image/svg+xml', json: 'application/json', woff2: 'font/woff2' };
var s = http.createServer(function (q, r) { var f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, function (e, b) { r.writeHead(e ? 404 : 200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); }); }).listen(0, async function () {
  var base = 'http://127.0.0.1:' + s.address().port + '/', n = await pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] });
  await Promise.all([0, 1, 2, 3].map(async function () {
    var c = await n.newContext({ viewport: { width: 1060, height: 596 }, reducedMotion: 'reduce' }), p = await c.newPage(), d; await p.goto(base + 'joueurs/');
    await p.evaluate(function () { Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: '7' }); });
    while ((d = L.shift())) { await p.goto(base + d + '/'); await p.waitForTimeout(3200); await p.evaluate(function () { ['joueurs-serie', 'qui-joue', 'joueurs-mot'].forEach(function (i) { var e = document.getElementById(i); if (e) e.style.setProperty('display', 'none', 'important'); }); });
      var t = await p.evaluate(function () { return document.body.innerText; }); if (/\b\d+\s*ans\b/.test(t)) { ko++; console.log(d + ' : un âge est à l’écran : ' + (/.{0,20}\d+\s*ans.{0,10}/.exec(t) || [''])[0]); }
      fs.writeFileSync(path.join(R, 'jeux/apercus', d + '.jpg'), await p.evaluate(async function (b) { var i = new Image(); i.src = 'data:image/png;base64,' + b; await i.decode(); var c = document.createElement('canvas'); c.width = 640; c.height = 360; var x = c.getContext('2d'); x.imageSmoothingQuality = 'high'; x.drawImage(i, 0, 0, 640, 360); return c.toDataURL('image/jpeg', 0.84).split(',')[1]; }, (await p.screenshot()).toString('base64')), 'base64'); }
    await c.close();
  })); await n.close(); s.close(); process.exit(ko ? 1 : 0);
});
