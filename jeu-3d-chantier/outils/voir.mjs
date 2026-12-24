// node outils/voir.mjs sortie.png "f=engins&m=pelleteuse&az=30" [largeur hauteur] : une image d'un modèle seul
import { page, base, fin } from './navigateur.mjs';
const [,, sortie, q, W = 900, H = 640] = process.argv;
const p = await page(+W, +H); p.on('console', m => { if (!/ReadPixels/.test(m.text())) console.log(m.text()); }); p.on('pageerror', e => console.log(e.message));
await p.goto(base + 'outils/galerie.html?' + q); await p.waitForFunction(() => window.pret, null, {timeout: 60000}); await p.screenshot({path: sortie}); await fin();
