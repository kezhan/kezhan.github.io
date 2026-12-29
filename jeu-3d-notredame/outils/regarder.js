#!/usr/bin/env node
// node jeu-3d-notredame/outils/regarder.js FOLDER [--taille=1024x768] name=code … : pictures of the place alone. code runs in the page with M (monde.js) ; e.g. nef="M.poser({p:V(-50,0,0),lacet:1.57,tangage:.1})"
'use strict';
const pw = require('playwright'), http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), T = { js: 'text/javascript', html: 'text/html', webp: 'image/webp' }, [, , dos, ...a] = process.argv, taille = (a.find(x => x.startsWith('--taille=')) || '--taille=1024x768').slice(9).split('x').map(Number);
(async () => {
  const s = http.createServer((q, r) => fs.readFile(path.join(R, decodeURIComponent(q.url.split('?')[0])), (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[q.url.split('?')[0].split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); })); await new Promise(o => s.listen(0, o)); fs.mkdirSync(dos, { recursive: true });
  const n = await pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), p = await n.newPage({ viewport: { width: taille[0], height: taille[1] } }); p.on('pageerror', e => console.log('ERR', e.message)); p.on('console', m => { if (m.type() !== 'log') console.log(m.text().slice(0, 1500)); });
  await p.goto(`http://127.0.0.1:${s.address().port}/jeu-3d-notredame/outils/voir.html`); await p.waitForFunction(() => window.M, null, { timeout: 55000 }).catch(() => console.log('not ready'));
  for (const x of a.filter(x => !x.startsWith('--'))) { const i = x.indexOf('='); await p.evaluate(c => { eval(c); M.sec(); M.sec(); }, x.slice(i + 1)); await p.evaluate(() => new Promise(o => { M.lancer(); let k = M.etat().images; const f = () => M.etat().images > k + 2 ? o() : setTimeout(f, 60); f(); })); await p.screenshot({ path: path.join(dos, x.slice(0, i) + '.png') }); }
  console.log(JSON.stringify(await p.evaluate(() => M.etat()))); await n.close(); s.close();
})();
