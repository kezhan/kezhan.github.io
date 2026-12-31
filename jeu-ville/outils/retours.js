#!/usr/bin/env node
/* Every game, opened from the open city, must lead back to the city: its way out on the first page, the ones that appear while playing, and its second pages.
 *   python3 -m http.server 8123 &
 *   node jeu-ville/outils/retours.js [--url http://localhost:8123/] [--part 1/3] [jeu-calcul …]        about a minute for a third. Exit code 1 if a game keeps the child away. */
'use strict';
const { chromium } = require('playwright'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; }, U = arg('url', 'http://localhost:8123/'), [k, n] = arg('part', '1/1').split('/').map(Number), AUTRES = ['academia', 'calendriers-avent', 'cartes', 'ile-aux-mots', 'partitions'], noms = process.argv.slice(2).filter(a => /^jeu-/.test(a) || AUTRES.includes(a));
const pages = fs.readdirSync(R).filter(d => (/^jeu-/.test(d) || AUTRES.includes(d)) && d !== 'jeu-ville' && fs.existsSync(path.join(R, d, 'index.html')) && (!noms.length || noms.includes(d))).flatMap(d => fs.readdirSync(path.join(R, d)).filter(f => /\.html$/.test(f)).map(f => d + '/' + (f === 'index.html' ? '' : f))).filter((x, i) => i % n === k - 1); let mal = 0, vus = 0;
(async () => {
  const b = await chromium.launch(), un = async () => {
    for (let u; (u = pages.shift());) {
      const c = await b.newContext({ viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true, serviceWorkers: 'block' }), p = await c.newPage(), dit = t => { mal++; console.log('  ! ' + u + ' : ' + t); }; vus++;
      try {
        await c.route(/jeu-ville\/(index\.html)?$/, r => r.fulfill({ contentType: 'text/html', body: '<p id="ici">city</p>' })); await c.addInitScript(() => { try { if (!sessionStorage.getItem('essai')) { sessionStorage.setItem('essai', '1'); sessionStorage.setItem('ville-retour', '1'); } } catch (e) { /* none */ } addEventListener('DOMContentLoaded', () => document.querySelectorAll('a[href^="https://kezhan.github.io/"]').forEach(a => { a.href = a.href.replace('https://kezhan.github.io', location.origin); })); });      // links written with the address of the site: here, the same page of this copy
        const sortir = async () => p.evaluate(() => { const l = [...document.querySelectorAll('a[href]')].filter(a => /\/(jeux|jeu-ville)\/(index\.html|noel\.html)?$/.test(a.pathname)), v = l.filter(a => { const q = a.getBoundingClientRect(); return q.width && getComputedStyle(a).visibility !== 'hidden'; }); return { n: l.length, v: v.length, texte: (v[0] || {}).textContent, jeux: v.filter(a => /\/jeux\//.test(a.pathname)).length }; });
        await p.goto(U + u, { waitUntil: 'load', timeout: 25000 }); await p.waitForTimeout(700); let s = await sortir();
        if (!s.n && /html$/.test(u)) { const r = await p.evaluate(() => { const a = document.querySelector('#retour, a[href="./"], a[href="index.html"], nav a[href$=".html"], header a[href$=".html"]'); return a && a.pathname; }); if (!r) dit('second page without a way back'); await c.close(); continue; }
        if (!s.v) dit('no way out on the first screen (' + s.n + ' hidden)'); else { if (s.jeux) dit('a link still goes to the list of games'); await p.evaluate(() => [...document.querySelectorAll('a[href]')].filter(a => /\/(jeux|jeu-ville)\//.test(a.pathname) && a.getBoundingClientRect().width)[0].click()); await p.waitForSelector('#ici', { timeout: 8000 }).catch(() => dit('the way out leads to ' + p.url())); }
        // a game that sends the child to the list by itself
        if (!s.v) { /* already said */ } else { await p.goto(U + u, { waitUntil: 'load' }); await p.evaluate(() => { location.href = '../jeux/'; }); await p.waitForSelector('#ici', { timeout: 8000 }).catch(() => dit('sent to the list: stays on ' + p.url())); }
      } catch (e) { dit(e.message.split('\n')[0]); } await c.close();
    }
  }; await Promise.all([un(), un(), un()]); await b.close(); console.log(vus + ' pages, ' + mal + ' problem(s).'); process.exitCode = mal ? 1 : 0;
})();
