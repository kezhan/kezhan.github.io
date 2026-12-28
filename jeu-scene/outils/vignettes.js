// node jeu-scene/outils/vignettes.js : refait les petites images de l'accueil et de l'univers (jeu-scene/vignettes/….webp, 400 x 300), dessinées par le jeu lui-même. À relancer quand une activité change d'allure.
'use strict';
const fs = require('fs'), path = require('path'), C = require('../../outils-jeux/tous.js'), Z = path.join(__dirname, '../vignettes'), L = require('../toile.js').L;
(async () => {
  const s = await C.serveur(), n = await require('playwright').chromium.launch(), p = await n.newPage(); fs.mkdirSync(Z, { recursive: true }); await p.goto('http://127.0.0.1:' + s.address().port + '/jeu-scene/'); let poids = 0;
  await p.evaluate(async () => { await document.fonts.load('700 20px "Baloo 2"'); await new Promise(z => Plateau.image('vraies/fayoum.webp', z)); });
  for (const m of L) { const u = await p.evaluate(async i => { const im = new Image(); im.src = SceneJeu.vignette(i, 400, 300); await im.decode(); const c = document.createElement('canvas'); c.width = 400; c.height = 300; const g = c.getContext('2d'); g.imageSmoothingQuality = 'high'; g.drawImage(im, 0, 0, 400, 300); return c.toDataURL('image/webp', 0.86); }, m.id), b = Buffer.from(u.split(',')[1], 'base64'); poids += b.length; fs.writeFileSync(path.join(Z, m.id + '.webp'), b); }
  await n.close(); s.close(); console.log(L.length + ' vignettes, ' + Math.round(poids / 1024) + ' Ko');
})();
