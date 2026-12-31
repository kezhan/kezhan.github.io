// node jeu-zoom/outils/apercu.js [address] : the picture of the game for the page of all the games (jeux/apercus/jeu-zoom.jpg, 640 × 360): the Earth, its places, and the way from the city to the galaxy.
const { chromium } = require('playwright'), fs = require('fs'), path = require('path');
(async () => {
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }), p = await b.newPage({ viewport: { width: 1280, height: 720 } });
  await p.goto((process.argv[2] || 'http://localhost:8123/') + 'jeu-zoom/?a=terre'); await p.waitForFunction(() => window.ZOOM && ZOOM.D.pret()); await p.addStyleTag({ content: '#haut, #fiche, #cran, #echelle, #credit, #dit { visibility: hidden !important; } body #rail { left: 200px !important; right: 200px !important; bottom: 26px !important; transform: scale(1.35); transform-origin: 50% 100%; } #epingles { transform: none; }' });
  await p.evaluate(() => { ZOOM.S.zone = [60, 34, 1160, 566]; ZOOM.aller(7.16, [34, 14]); }); await p.waitForTimeout(3500); const i = (await p.screenshot()).toString('base64');
  const j = await p.evaluate(async s => { const i = new Image(); i.src = 'data:image/png;base64,' + s; await i.decode(); const c = document.createElement('canvas'); c.width = 640; c.height = 360; const x = c.getContext('2d'); x.imageSmoothingQuality = 'high'; x.drawImage(i, 0, 0, 640, 360); return c.toDataURL('image/jpeg', .84).split(',')[1]; }, i);
  fs.writeFileSync(path.join(__dirname, '../../jeux/apercus/jeu-zoom.jpg'), j, 'base64'); await b.close();
})();
