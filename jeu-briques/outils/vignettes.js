#!/usr/bin/env node
// node jeu-briques/outils/vignettes.js [chien maison…] : refait les images de l'accueil (images/<modèle>.webp, 480 × 360) avec la vraie 3D du jeu.
'use strict';
const fs = require('fs'), path = require('path'), C = require('../../outils-jeux/tous.js'), D = path.join(__dirname, '../images'); global.window = global; require('../pieces.js'); require('../modeles.js');
(async () => {
  const voulus = process.argv.slice(2), s = await C.serveur(), nav = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), p = await nav.newPage({ viewport: { width: 1000, height: 760 } }); fs.mkdirSync(D, { recursive: true });
  await p.goto(`http://127.0.0.1:${s.address().port}/jeu-briques/?presse`); await p.waitForFunction(() => window.Briquetier);
  for (const m of Modeles.liste.filter(m => !voulus.length || voulus.includes(m.id))) {
    await p.evaluate(id => Briquetier.modele(id), m.id); await p.waitForFunction(() => Briquetier.vue() && document.querySelector('#outils [data-a="go"]'));
    const b = await p.evaluate(async () => { const v = Briquetier.vue(); v.photo(960, 720, '#f1d7ac'); const u = v.photo(960, 720, '#f1d7ac'), i = new Image(); i.src = u; await i.decode(); const c = document.createElement('canvas'); c.width = 480; c.height = 360; const x = c.getContext('2d'); x.imageSmoothingQuality = 'high'; x.drawImage(i, 0, 0, 480, 360); return c.toDataURL('image/webp', 0.86).split(',')[1]; });
    fs.writeFileSync(path.join(D, m.id + '.webp'), b, 'base64'); console.log(m.id, Math.round(b.length * 0.75 / 1024) + ' Ko');
  }
  await nav.close(); s.close();
})();
