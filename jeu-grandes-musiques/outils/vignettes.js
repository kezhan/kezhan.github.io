// node jeu-grandes-musiques/outils/vignettes.js : refait les petites images des musiques pour l'univers (jeu-grandes-musiques/vignettes/, 240 x 200). À relancer quand une scène change.
'use strict';
const fs = require('fs'), path = require('path'), C = require('../../outils-jeux/tous.js'), Z = path.join(__dirname, '../vignettes'), L = require('../morceaux.js').L;
(async () => {
  const s = await C.serveur(), n = await require('playwright').chromium.launch(), p = await n.newPage({ viewport: { width: 1024, height: 768 }, reducedMotion: 'reduce' }); fs.mkdirSync(Z, { recursive: true }); await p.goto('http://127.0.0.1:' + s.address().port + '/jeu-grandes-musiques/'); await p.waitForFunction('window.MusiquesJeu');
  for (const m of L) { const u = await p.evaluate(id => { const g = document.createElement('canvas'), c = document.createElement('canvas'); MusiquesJeu.vignette(g, Morceaux.un(id), 720, 600); c.width = 240; c.height = 200; const x = c.getContext('2d'); x.imageSmoothingQuality = 'high'; x.drawImage(g, 0, 0, 240, 200); return c.toDataURL('image/webp', 0.84); }, m.id); fs.writeFileSync(path.join(Z, m.id + '.webp'), Buffer.from(u.split(',')[1], 'base64')); }
  await n.close(); s.close(); console.log(L.length + ' vignettes');
})();
