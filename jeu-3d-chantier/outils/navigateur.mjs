// Commun aux scripts d'essai : un petit serveur à la racine du site et un Chromium avec WebGL logiciel.
import { createRequire } from 'module';
import http from 'http';
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';
const require = createRequire(import.meta.url);
let chromium;
try { ({ chromium } = require('playwright')); } catch (e) { ({ chromium } = createRequire('/opt/node22/lib/node_modules/')('playwright')); }
const racine = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..');
const types = {'.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.glb': 'model/gltf-binary', '.jpg': 'image/jpeg'};
export const srv = http.createServer((q, r) => {
  let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html';
  fs.readFile(f, (e, d) => { if (e) { r.writeHead(404); r.end(); } else { r.writeHead(200, {'content-type': types[path.extname(f)] || 'text/plain', 'cache-control': 'no-store'}); r.end(d); } });
}).listen(0);
await new Promise(r => srv.on('listening', r));
export const base = `http://localhost:${srv.address().port}/jeu-3d-chantier/`;
export const nav = await chromium.launch({args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist']});
export async function contexte(W, H, o = {}) {
  const c = await nav.newContext(Object.assign({viewport: {width: W, height: H}, hasTouch: true, isMobile: Math.min(W, H) < 500}, o));
  await c.route('**fonts.g*/**', r => r.fulfill({status: 200, contentType: 'text/css', body: ''}));      // pas de réseau ici
  return c;
}
export async function page(W, H, o) { return (await contexte(W, H, o)).newPage(); }
export async function fin() { await nav.close(); srv.close(); }
