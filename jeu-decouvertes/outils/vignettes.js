// node jeu-decouvertes/outils/vignettes.js : refait les petites images de l'accueil et de l'univers (jeu-decouvertes/vignettes/….webp, 400 x 300), dessinées par le jeu lui-même. À relancer quand une activité change d'allure.
// --langue=en : les mêmes, avec les mots en anglais, dans vignettes/en/.
'use strict';
const fs = require('fs'), path = require('path'), C = require('../../outils-jeux/tous.js'), LANGUE = (process.argv.find(a => a.startsWith('--langue=')) || '').slice(9), Z = path.join(__dirname, '../vignettes', LANGUE), L = require('../toile.js').L;
(async () => {
  const s = await C.serveur(), n = await require('playwright').chromium.launch(), p = await n.newPage(); fs.mkdirSync(Z, { recursive: true }); if (LANGUE) await p.addInitScript(l => localStorage.setItem('joueurs-langue', JSON.stringify({ l })), LANGUE); await p.goto('http://127.0.0.1:' + s.address().port + '/jeu-decouvertes/'); let poids = 0;
  if (LANGUE) await p.waitForFunction(l => window.Langues && Langues.active && Langues.langue === l, LANGUE);
  await p.evaluate(async () => { await document.fonts.load('700 20px "Baloo 2"');  });
  for (const m of L) { const u = await p.evaluate(async i => { const im = new Image(); im.src = DecouvertesJeu.vignette(i, 400, 300); await im.decode(); const c = document.createElement('canvas'); c.width = 400; c.height = 300; const g = c.getContext('2d'); g.imageSmoothingQuality = 'high'; g.drawImage(im, 0, 0, 400, 300); return c.toDataURL('image/webp', 0.86); }, m.id), b = Buffer.from(u.split(',')[1], 'base64'); poids += b.length; fs.writeFileSync(path.join(Z, m.id + '.webp'), b); }
  await n.close(); s.close(); console.log(L.length + ' vignettes, ' + Math.round(poids / 1024) + ' Ko');
})();
