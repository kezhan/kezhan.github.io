#!/usr/bin/env node
// node jeu-recits/outils/vignettes.js : refait les petites images des récits pour l'univers (jeu-recits/vignettes/, 240 x 200). À relancer quand une scène change.
'use strict';
const fs = require('fs'), path = require('path'), C = require('../../outils-jeux/tous.js'), Z = path.join(__dirname, '../vignettes'), L = require('../recits.js').L;
(async () => {
  const s = await C.serveur(), n = await require('playwright').chromium.launch(), p = await n.newPage({ viewport: { width: 1024, height: 768 }, reducedMotion: 'reduce' }); fs.mkdirSync(Z, { recursive: true }); await p.goto('http://127.0.0.1:' + s.address().port + '/jeu-recits/'); await p.waitForFunction('window.RecitsJeu'); await p.evaluate(() => document.fonts.ready);
  for (const r of L) { const u = await p.evaluate(async id => { const v = document.querySelector('[data-va="' + id + '"] svg').cloneNode(true); v.setAttribute('xmlns', 'http://www.w3.org/2000/svg'); v.setAttribute('width', 720); v.setAttribute('height', 600); const i = new Image(); i.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(new XMLSerializer().serializeToString(v)); await i.decode(); const c = document.createElement('canvas'); c.width = 240; c.height = 200; const x = c.getContext('2d'); x.imageSmoothingQuality = 'high'; x.drawImage(i, 0, 0, 240, 200); return c.toDataURL('image/webp', 0.82); }, r.id); fs.writeFileSync(path.join(Z, r.id + '.webp'), Buffer.from(u.split(',')[1], 'base64')); }
  await n.close(); s.close(); console.log(L.length + ' vignettes');
})();
