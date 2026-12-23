#!/usr/bin/env node
// Planche-contact : colle des captures en une seule image (2000 px de large au plus) pour relire vite.
//   node jeu-lecture/outils/planche.js <sortie.png> <colonnes> <capture1.png> <capture2.png> …
'use strict';
const { chromium } = require('playwright'), path = require('path'), fs = require('fs');
(async () => {
  const [sortie, colonnes, ...images] = process.argv.slice(2);
  if (!sortie || !images.length) { console.log('usage : node planche.js <sortie.png> <colonnes> <captures…>'); process.exit(2); }
  const n = +colonnes || 4, largeur = Math.floor((2000 - 8 * (n + 1)) / n);
  const html = '<body style="margin:0;padding:8px;background:#2b2140;display:grid;grid-template-columns:repeat(' + n + ',' + largeur + 'px);gap:8px;font:13px sans-serif;color:#fff;width:' + (n * largeur + 8 * (n - 1)) + 'px">' +
    images.map(f => '<figure style="margin:0"><img style="width:100%;display:block" src="data:image/png;base64,' + fs.readFileSync(f).toString('base64') + '"><figcaption style="padding:2px 0 4px;overflow:hidden;white-space:nowrap">' + path.basename(path.dirname(f)) + ' / ' + path.basename(f, '.png') + '</figcaption></figure>').join('') + '</body>';
  const nav = await chromium.launch(), page = await nav.newPage({ viewport: { width: 2000, height: 800 } });
  await page.setContent(html); await page.waitForTimeout(300);
  await page.screenshot({ path: sortie, fullPage: true });
  await nav.close(); console.log(sortie);
})();
