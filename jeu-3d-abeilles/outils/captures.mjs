// Prend les images qui servent à juger la beauté du jeu, toute la qualité gardée (?beau) :
//   node outils/captures.mjs avant      # -> outils/avant-apres/avant-*.jpg
//   node outils/captures.mjs apres
import { createRequire } from 'module';
import http from 'http';
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';
const require = createRequire(import.meta.url);
let chromium;
try { ({ chromium } = require('playwright')); } catch (e) { ({ chromium } = createRequire('/opt/node22/lib/node_modules/')('playwright')); }
const ici = path.dirname(fileURLToPath(import.meta.url)), racine = path.resolve(ici, '..', '..');
const types = {'.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.glb': 'model/gltf-binary'};
const srv = http.createServer((q, r) => {
  let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html';
  fs.readFile(f, (e, d) => { if (e) { r.writeHead(404); r.end(); } else { r.writeHead(200, {'content-type': types[path.extname(f)] || 'text/plain'}); r.end(d); } });
}).listen(0);
await new Promise(r => srv.on('listening', r));
const base = `http://localhost:${srv.address().port}/jeu-3d-abeilles/`;
const quand = process.argv[2] || 'apres', dossier = path.join(ici, 'avant-apres');
fs.mkdirSync(dossier, {recursive: true});
const nav = await chromium.launch({args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist']});
const ctx = await nav.newContext({viewport: {width: 1180, height: 820}, hasTouch: true});
const p = await ctx.newPage();
await p.route('**fonts.g*/**', r => r.fulfill({status: 200, contentType: 'text/css', body: ''}));
p.on('pageerror', e => console.log('erreur de page :', e.message));
const photo = nom => p.screenshot({path: path.join(dossier, `${quand}-${nom}.jpg`), type: 'jpeg', quality: 82});
const ouvrir = async (age, m) => { await p.goto(base + `index.html?age=${age}&m=${m}&beau`); await p.waitForFunction(() => window.__ruche && window.__ruche.etat().ecran === 'jeu' && !window.__ruche.etat().bloque, null, {timeout: 90000}); await p.waitForTimeout(2500); };
// attendre que le jeu ait vraiment avancé de `s` secondes (le rendu logiciel est lent)
const laisser = s => p.evaluate(s => { const m = window.__ruche.monde, t0 = m.temps; return new Promise(f => { const v = () => m.temps - t0 >= s ? f() : setTimeout(v, 100); v(); }); }, s);

await ouvrir(4, 1); await photo('pre');
// l'abeille butine un pissenlit, vue de près
await p.evaluate(() => { const m = window.__ruche.monde, f = m.fleurs.filter(f => f.espece === 'pissenlit').sort((a, b) => a.coeur.distanceTo(m.abeille.pos) - b.coeur.distanceTo(m.abeille.pos))[0]; m.allerSur(f.cible); });
await p.waitForFunction(() => window.__ruche.monde.abeille.mode === 'pose', null, {timeout: 90000}); await laisser(1.2); await photo('butine');
await ouvrir(7, 3); await photo('insectes');
await p.evaluate(() => { const m = window.__ruche.monde; m.placer(17, 14); }); await laisser(2); await photo('massif');
await ouvrir(7, 5); await photo('reine');
await ouvrir(7, 4); await photo('alveole');
await ouvrir(7, 6); await photo('cycle');
await ouvrir(4, 8); await photo('larves');
await p.goto(base + 'index.html?beau'); await p.waitForFunction(() => window.__ruche, null, {timeout: 90000}); await p.waitForTimeout(1500); await photo('accueil');
await nav.close(); srv.close();
