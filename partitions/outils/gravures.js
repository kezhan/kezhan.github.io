#!/usr/bin/env node
// node partitions/outils/gravures.js [chanson …] : les pages rangées serrées se déplient à l'identique dans un vrai navigateur.
// Pour chaque chanson : ce que gravures.js déplie est, au caractère près, ce que gzip rend ; dix niveaux ; une page se montre ; aucune erreur.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), zlib = require('zlib'), { chromium } = require('playwright'), R = path.join(__dirname, '../..'), P = path.join(R, 'partitions');
const T = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css' };
const srv = http.createServer((q, r) => { const f = path.join(R, decodeURIComponent(q.url.split('?')[0])); fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[path.extname(f)] || 'application/octet-stream' }); r.end(e ? '' : b); }); });
srv.listen(0, async () => {
  const B = 'http://localhost:' + srv.address().port, nav = await chromium.launch(), c = await nav.newContext({ viewport: { width: 1024, height: 768 } });
  const file = (process.argv.length > 2 ? process.argv.slice(2) : fs.readdirSync(P).filter(f => /\.html$/.test(f) && f !== 'index.html').map(f => f.slice(0, -5))), total = file.length; let ko = 0, lent = 0;
  await c.route(u => !u.href.startsWith(B), r => r.abort());
  await c.addInitScript(() => { const o = Element.prototype.insertAdjacentHTML; Element.prototype.insertAdjacentHTML = function (ou, h) { if (this.className === 'gravures') window.DEPLIE = h; return o.call(this, ou, h); }; });
  const un = async () => { for (let nom; (nom = file.shift());) {
    const p = await c.newPage(), dit = []; p.on('pageerror', e => dit.push('erreur : ' + e.message)); p.on('response', r => { if (r.status() > 399) dit.push(r.status() + ' ' + r.url()); });
    try {
      const page = fs.readFileSync(path.join(P, nom + '.html'), 'utf8'), m = page.match(/<script class="gravures" type="text\/plain">([^<]*)</);
      await p.goto(B + '/partitions/' + nom + '.html', { waitUntil: 'load' });
      if (!m) dit.push('la page n’est pas serrée : python3 partitions/outils/graver.py --serrer ' + nom);
      else {
        const e = await p.evaluate(() => ({ h: window.DEPLIE, niveaux: new Set([].map.call(document.querySelectorAll('.feuille > .page > svg'), s => s.parentNode.dataset.niveau)).size, vues: [].filter.call(document.querySelectorAll('.page'), x => x.getBoundingClientRect().height > 50).length, reste: document.querySelectorAll('script.gravures').length }));
        if (e.h !== zlib.gunzipSync(Buffer.from(m[1], 'base64')).toString('utf8')) dit.push('déplié autrement que gzip');
        if (e.niveaux !== 10) dit.push(e.niveaux + ' niveaux'); if (!e.vues) dit.push('aucune page ne se montre'); if (e.reste) dit.push('le sac est resté dans la page');
      }
      lent = Math.max(lent, page.length);
    } catch (e) { dit.push(e.message.split('\n')[0]); }
    await p.close(); if (dit.length) { ko++; console.log('✗ ' + nom + ' : ' + dit.join(' ; ')); }
  } };
  await Promise.all([un(), un(), un()]); await nav.close(); srv.close();
  console.log(total + ' chansons, ' + ko + ' en défaut ; la plus lourde : ' + (lent / 1e6).toFixed(2) + ' Mo.'); process.exit(ko ? 1 : 0);
});
