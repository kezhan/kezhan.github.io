// Mesure la charge de chaque mission : appels de dessin, triangles, temps de calcul d'une image, temps de
// préparation d'une mission et délai entre le doigt et la réaction, processeur ralenti 4 fois (comme une tablette modeste).
//
//   node outils/mesurer.mjs            # cinq missions, tablette 1180x820, toute la qualité (?beau)
//   TOUT=1 node outils/mesurer.mjs     # les dix-huit missions (six minutes)
//
// Le rendu logiciel de Chromium ne dit rien de la vitesse d'une vraie carte graphique : on compte donc ce que le jeu
// lui demande (appels, triangles) et ce que coûte le JavaScript, qui, lui, se compare d'une version à l'autre.
import { createRequire } from 'module';
import http from 'http';
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';
const require = createRequire(import.meta.url);
let chromium;
try { ({ chromium } = require('playwright')); } catch (e) { ({ chromium } = createRequire('/opt/node22/lib/node_modules/')('playwright')); }
const racine = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..');
const types = {'.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.glb': 'model/gltf-binary'};
const srv = http.createServer((q, r) => {
  let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html';
  fs.readFile(f, (e, d) => { if (e) { r.writeHead(404); r.end(); } else { r.writeHead(200, {'content-type': types[path.extname(f)] || 'text/plain'}); r.end(d); } });
}).listen(0);
await new Promise(r => srv.on('listening', r));
const base = `http://localhost:${srv.address().port}/jeu-3d-abeilles/`;
const nav = await chromium.launch({args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist']});
const ctx = await nav.newContext({viewport: {width: 1180, height: 820}, hasTouch: true});
const p = await ctx.newPage();
await p.route('**fonts.g*/**', r => r.fulfill({status: 200, contentType: 'text/css', body: ''}));
p.on('pageerror', e => console.log('erreur de page :', e.message));
const cdp = await ctx.newCDPSession(p);
const lignes = [];
const LISTE = process.env.TOUT ? [4, 7].flatMap(a => [1, 2, 3, 4, 5, 6, 7, 8, 9].map(k => [a, k])) : [[4, 5], [4, 9], [7, 2], [7, 5], [7, 8]];
for (const [age, k] of LISTE) {
  await cdp.send('Emulation.setCPUThrottlingRate', {rate: 1});
  await p.goto(base + `index.html?age=${age}&m=${k}&beau`);
  await p.waitForFunction(() => window.__ruche && window.__ruche.etat().ecran === 'jeu', null, {timeout: 90000});
  await p.waitForTimeout(1500);
  await cdp.send('Emulation.setCPUThrottlingRate', {rate: 4});
  const r = await p.evaluate(async () => {
    const R = window.__ruche, m = R.monde, toile = document.getElementById('toile');
    const med = t => t.sort((a, b) => a - b)[t.length >> 1];
    // une image : le calcul (maj), puis le dessin tel que le navigateur le voit partir (sans attendre la carte graphique)
    const tm = [], tr = [];
    for (let i = 0; i < 16; i++) { let a = performance.now(); m.maj(1 / 60); let b = performance.now(); m.rendre(); tm.push(b - a); tr.push(performance.now() - b); }
    // les ombres ne sont refaites qu'une image sur deux : on compte deux images de suite et on garde la moyenne et la pire
    const a1 = m.info.calls, t1 = m.info.triangles; m.rendre();
    const info = {appels: Math.round((a1 + m.info.calls) / 2), triangles: Math.round((t1 + m.info.triangles) / 2), pireA: Math.max(a1, m.info.calls), pireT: Math.max(t1, m.info.triangles)};
    // le doigt : du pointerdown jusqu'à la fin du travail du jeu
    const tt = [];
    for (let i = 0; i < 12; i++) {
      const x = innerWidth * (0.3 + 0.04 * i), y = innerHeight * (0.45 + 0.03 * (i % 4));
      const a = performance.now();
      toile.dispatchEvent(new PointerEvent('pointerdown', {clientX: x, clientY: y, pointerId: 1, bubbles: true, cancelable: true}));
      toile.dispatchEvent(new PointerEvent('pointerup', {clientX: x, clientY: y, pointerId: 1, bubbles: true}));
      tt.push(performance.now() - a);
      await new Promise(f => setTimeout(f, 30));
    }
    return Object.assign(info, {id: R.etat().id, calcul: med(tm), dessin: med(tr), doigt: med(tt), doigtMax: Math.max(...tt)});
  });
  // la préparation de la mission (le moment où l'image peut se figer)
  const prep = await p.evaluate(() => { const R = window.__ruche, t = R.TYPES, e = R.etat(); if (e.lieu !== 'ruche') return 0; const a = performance.now(); R.monde.installer({abeilles: {ouvriere: 8, male: 4, reine: true}}); return performance.now() - a; });
  lignes.push({age, k, ...r, prep});
  console.log(`${age} ans m${k} ${r.id.padEnd(14)} appels ${String(r.appels).padStart(5)}  triangles ${String(r.triangles).padStart(8)}  calcul ${r.calcul.toFixed(2)} ms  dessin(JS) ${r.dessin.toFixed(1)} ms  doigt ${r.doigt.toFixed(1)} ms (max ${r.doigtMax.toFixed(1)})  installer ${prep.toFixed(0)} ms`);
}
const moy = c => (lignes.reduce((s, l) => s + l[c], 0) / lignes.length);
console.log(`\nmoyennes : appels ${moy('appels').toFixed(0)}, triangles ${moy('triangles').toFixed(0)}, calcul ${moy('calcul').toFixed(2)} ms, dessin(JS) ${moy('dessin').toFixed(1)} ms, doigt ${moy('doigt').toFixed(1)} ms`);
console.log('pire : appels ' + Math.max(...lignes.map(l => l.pireA)) + ', triangles ' + Math.max(...lignes.map(l => l.pireT)));
await nav.close(); srv.close();
