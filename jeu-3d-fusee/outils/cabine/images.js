#!/usr/bin/env node
// node jeu-3d-fusee/outils/cabine/images.js [vue…] : les images de secours (sans WebGL), une par vue de cabine-vues.js, prises dans la vraie page 3D → images/cabine/<vue>.webp.
'use strict';
const pw = require('playwright'), http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../../..'), OU = path.join(R, 'jeu-3d-fusee/images/cabine'), L = 1200, H = 900, veut = process.argv.slice(2);
(async () => {
  const s = http.createServer((q, r) => fs.readFile(path.join(R, decodeURIComponent(q.url.split('?')[0])), (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': { js: 'text/javascript', css: 'text/css', html: 'text/html', webp: 'image/webp' }[q.url.split('?')[0].split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); })).listen(0); await new Promise(k => s.on('listening', k));
  const nav = await pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), p = await (await nav.newContext({ viewport: { width: L, height: H }, reducedMotion: 'reduce' })).newPage(); p.setDefaultTimeout(60000);
  await p.route(/fonts\.g(oogleapis|static)\.com/, r => r.abort()); await p.goto(`http://127.0.0.1:${s.address().port}/jeu-3d-fusee/cabine.html?essai&net`); await p.waitForFunction(() => window.__lieu); fs.mkdirSync(OU, { recursive: true }); let poids = 0;
  const noms = await p.evaluate(async () => { const m = await import('./cabine-vues.js'), pl = await import('./cabine-plat.js'); window.V = m.VUES; window.PL = pl; return Object.keys(m.VUES); });
  for (const n of noms.filter(n => !veut.length || veut.includes(n))) {
    const b = await p.evaluate(n => { const M = __lieu.M, v = V[n]; M.bouger(v.debout ? 1 : 0); M.cadre({ x: 0, y: 0, w: innerWidth, h: innerHeight }); M.plan({ oeil: v.oeil, vers: v.vers, l: 0, h: Math.max(v.h, v.l / PL.COTE) * PL.MARGE }); M.sec(); return M.rendu.domElement.toDataURL('image/webp', .8); }, n);
    const o = Buffer.from(b.split(',')[1], 'base64'); fs.writeFileSync(path.join(OU, n + '.webp'), o); poids += o.length; }
  console.log('images : ' + Math.round(poids / 1000) + ' ko'); await nav.close(); s.close();
})().catch(e => { console.error(e.message); process.exit(1); });
