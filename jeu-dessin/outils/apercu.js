// Fabrique apercu.jpg (640 × 360) : une vraie capture du jeu, la leçon du poisson, au moment des écailles. Serveur sur le port 8811, depuis la racine du site.
'use strict';
var chromium = require('playwright').chromium, path = require('path'), POL = process.env.POLICES || '';
(async function () {
  var n = await chromium.launch(), c = await n.newContext({ viewport: { width: 1067, height: 600 }, deviceScaleFactor: 1.2, hasTouch: true }), p = await c.newPage();
  if (POL) await c.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { var u = r.request().url(), css = /css2/.test(u); r.fulfill({ path: path.join(POL, css ? 'b.css' : path.basename(u)), contentType: css ? 'text/css' : 'font/woff2', headers: { 'access-control-allow-origin': '*' } }); });
  await p.goto('http://localhost:8811/jeu-dessin/'); await p.evaluate(function () { localStorage.setItem('atelier-du-peintre-1', JSON.stringify({ son: true, faits: { 4: { ballons: 1, soleil: 1, mer: 1, herisson: 1 }, 7: {} } })); }); await p.reload();
  await p.tap('.age[data-age="4"]'); await p.tap('.lecon[data-id="poisson"]'); await p.waitForTimeout(150);
  for (var i = 0; i < 40; i++) {
    var s = await p.evaluate(function () { var A = __atelier, S = A.S(); if (S.phase !== 'dessin') return null; if (S.e === 4) return null; var x = A.restantes()[0], r = document.getElementById('vif').getBoundingClientRect(), k = r.width / 1000; return (x.c.pt ? [x.c.pt, [x.c.pt[0] + 3, x.c.pt[1]]] : x.c.p).map(function (q, i) { return [r.left + (q[0] + 7 * Math.sin(i / 8)) * k, r.top + (q[1] + 7 * Math.cos(i / 7)) * k]; }); });
    if (!s) break; await p.mouse.move(s[0][0], s[0][1]); await p.mouse.down(); for (var q of s) await p.mouse.move(q[0], q[1]); await p.mouse.up();
  }
  await p.waitForTimeout(1500); var b = await p.screenshot(); await p.setContent('<canvas id="c" width="640" height="360"></canvas>');
  var u = await p.evaluate(async function (d) { var i = new Image(); i.src = 'data:image/png;base64,' + d; await i.decode(); var c = document.getElementById('c'), x = c.getContext('2d'); x.imageSmoothingQuality = 'high'; x.drawImage(i, 0, 0, 640, 360); return c.toDataURL('image/jpeg', 0.88); }, b.toString('base64'));
  require('fs').writeFileSync(path.join(__dirname, '..', 'apercu.jpg'), Buffer.from(u.split(',')[1], 'base64')); await n.close();
})();
