#!/usr/bin/env node
// node jeu-engrenages/outils/apercu.js : refait apercu.jpg (640 × 360) et sa copie jeux/apercus/jeu-engrenages.jpg.
// La vignette montre un vrai moment du jeu : « L'atelier en fête » (4 ans) au moment où les trois machines tournent.
// Il faut le site servi sur un port local : node jeu-engrenages/outils/apercu.js http://127.0.0.1:8000
'use strict';
const path = require('path'), fs = require('fs'), { chromium } = require('playwright');
const base = process.argv[2];
if (!base) { console.log('usage : node apercu.js http://127.0.0.1:port'); process.exit(1); }
(async () => {
  const nav = await chromium.launch(), page = await nav.newPage({ viewport: { width: 960, height: 540 }, deviceScaleFactor: 2 });
  await page.goto(base + '/jeu-engrenages/');
  await page.evaluate(() => localStorage.setItem('engrenages-atelier', JSON.stringify({ muet: true, fait: { '4': { roues: 9, bascule: 6, pente: 6, machines: 3 }, '7': {} } })));
  await page.reload(); await page.evaluate(() => document.fonts.ready);
  await page.click('.age[data-age="4"]'); await page.click('.atelier[data-i="3"]'); await page.waitForTimeout(500);
  const sol = await page.evaluate(() => Defis.ATELIERS['4'][3].defis[3].solution);
  for (let k = 0; k < sol.length; k++) { await page.click('#tiroir .piece[data-z="' + sol[k] + '"]:not(.partie)'); await page.click('.axe[data-cible="' + k + '"] .trou', { force: true }); await page.waitForTimeout(250); }
  await page.waitForSelector('#suite'); await page.waitForTimeout(700);
  const grand = await page.screenshot({ type: 'png' });
  await page.setViewportSize({ width: 640, height: 360 });
  await page.setContent('<body style="margin:0"><img style="display:block;width:640px;height:360px" src="data:image/png;base64,' + grand.toString('base64') + '"></body>');
  const jpg = await page.screenshot({ type: 'jpeg', quality: 86, clip: { x: 0, y: 0, width: 640, height: 360 }, scale: 'css' });
  fs.writeFileSync(path.join(__dirname, '..', 'apercu.jpg'), jpg);
  fs.writeFileSync(path.join(__dirname, '..', '..', 'jeux', 'apercus', 'jeu-engrenages.jpg'), jpg);
  await nav.close(); console.log('apercu.jpg : ' + jpg.length + ' octets');
})();
