// node jeu-ville/outils/apercu.js [adresse] : l'image de la ville pour la page des jeux (jeux/apercus/jeu-ville.jpg) et la grande vue de son entrée (jeux/monde/vue-ville.webp) : la voiture dans une vraie rue, sans boutons.
const { chromium } = require('playwright'), fs = require('fs'), path = require('path');
(async () => {
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }), p = await b.newPage({ viewport: { width: 1280, height: 720 } });
  await p.goto((process.argv[2] || 'http://localhost:8123/') + 'jeu-ville/?ville=luxembourg'); await p.waitForSelector('#accueil:not([hidden])'); await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue'); await p.waitForTimeout(2500);
  await p.evaluate(() => VILLE.poser(...VILLE.rueLarge())); await p.keyboard.press('KeyV'); await p.waitForTimeout(800); await p.keyboard.down('ArrowUp'); await p.evaluate(() => VILLE.avance(1.2)); await p.waitForTimeout(1500);
  await p.addStyleTag({ content: 'body > *:not(#toile) { visibility: hidden !important; } #toile { visibility: visible !important; }' }); for (const [w, h, W, H, type, ou] of [[1280, 720, 640, 360, 'image/jpeg', 'apercus/jeu-ville.jpg'], [1600, 560, 1600, 560, 'image/webp', 'monde/vue-ville.webp']]) {
    await p.setViewportSize({ width: w, height: h }); await p.waitForTimeout(700); const i = (await p.screenshot()).toString('base64');
    const j = await p.evaluate(async ([s, W, H, type]) => { const i = new Image(); i.src = 'data:image/png;base64,' + s; await i.decode(); const c = document.createElement('canvas'); c.width = W; c.height = H; const x = c.getContext('2d'); x.imageSmoothingQuality = 'high'; x.drawImage(i, 0, 0, W, H); return c.toDataURL(type, .84).split(',')[1]; }, [i, W, H, type]);
    fs.writeFileSync(path.join(__dirname, '../../jeux', ou), j, 'base64');
  }
  await b.close();
})();
