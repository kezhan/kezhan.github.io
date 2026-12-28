#!/usr/bin/env node
// Des captures de plusieurs jeux avec un joueur d'essai, l'accueil puis deux écrans plus loin, à regarder côte à côte (mosaique.js).
//   node outils-jeux/captures.js DOSSIER jeu-son jeu-pomme … [--age=12] [--decor=0|1|2] [--taille=390x844] [--dedans]
// --decor : le ton du graphisme (joueurs/ton.js) ; --dedans : touche aussi la première porte, puis la première mission. Le serveur est ici, rien à lancer.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright'), R = path.join(__dirname, '..'), A = process.argv.slice(2), opt = (n, d) => (A.find(a => a.startsWith('--' + n + '=')) || '=' + d).split('=')[1], [D, ...jeux] = A.filter(a => !a.startsWith('--')), [w, h] = opt('taille', '900x640').split('x').map(Number);
const T = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.svg': 'image/svg+xml', '.webp': 'image/webp', '.png': 'image/png', '.jpg': 'image/jpeg', '.woff2': 'font/woff2', '.json': 'application/json' };
const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[path.extname(f)] || 'application/octet-stream' }); r.end(e ? '' : b); }); });
if (!D || !jeux.length) { console.log('node outils-jeux/captures.js DOSSIER jeu-son …'); process.exit(1); } fs.mkdirSync(D, { recursive: true });
srv.listen(0, async () => {
  const B = 'http://localhost:' + srv.address().port + '/', b = await chromium.launch(), un = async () => { for (let x; (x = jeux.shift());) {
    const c = await b.newContext({ viewport: { width: w, height: h } }), p = await c.newPage(), nom = path.join(D, x.replace(/[^\w-]/g, '_')); p.on('pageerror', e => console.log(x, e.message));
    try { await p.goto(B + 'joueurs/'); await p.evaluate(([age, d]) => { Joueurs.choisir(Joueurs.creer({ nom: 'Léa', perso: 'panda', couleur: Joueurs.COULEURS[3], age }).id); if (d) Joueurs.decor(Joueurs.actif().id, +d); }, [opt('age', '9'), opt('decor', '')]);
      await p.goto(B + x + (/\.html/.test(x) ? '' : '/')); await p.waitForTimeout(2500); await p.screenshot({ path: nom + '.png' });
      if (A.includes('--dedans')) for (const l of ['a', 'b']) { await p.evaluate(() => { const v = e => { const r = e.getBoundingClientRect(); return r.width > 40 && r.height > 30 && r.top >= 50 && getComputedStyle(e).visibility !== 'hidden' && !e.disabled && !/Jeux|Plus facile|Léa|^\?|libre/.test(e.textContent); }, t = [...document.querySelectorAll('[data-entree],main button,section button,section [data-g]')].filter(v), e = t.find(e => e.matches('[data-entree],.brille,.ici,.suivant,.prochain,.appel')) || t[0]; if (e) e.dispatchEvent(new MouseEvent('click', { bubbles: true })); }); await p.waitForTimeout(1500); await p.screenshot({ path: nom + '-' + l + '.png' }); }
    } catch (e) { console.log(x, e.message.split('\n')[0]); } await c.close(); } };
  await Promise.all([un(), un(), un()]); await b.close(); srv.close();
});
