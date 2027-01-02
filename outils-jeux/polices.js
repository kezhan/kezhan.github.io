#!/usr/bin/env node
/* node outils-jeux/polices.js [--pages[=jeu-route,partitions]] : aucune page ne demande une police à un autre serveur.
 * Sans option, lit les fichiers du dépôt (une seconde) : adresses de polices, feuilles de style et @font-face d'ailleurs, liens vers polices/polices.css, fichiers et licences.
 * --pages ouvre les pages dans un navigateur, et signale toute police et toute feuille de style demandée ailleurs, même par un script, ou introuvable. Un dossier ou une page, séparés par des virgules ; sans rien, toutes celles du site. */
'use strict';
const fs = require('fs'), path = require('path'), { execFileSync } = require('child_process'), R = path.join(__dirname, '..'), opt = process.argv.find(a => /^--pages/.test(a));
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
const tous = execFileSync('git', ['-C', R, 'ls-files', '-co', '--exclude-standard'], { maxBuffer: 1e9 }).toString().split('\n').filter(f => f && fs.existsSync(path.join(R, f)));
const lire = f => fs.readFileSync(path.join(R, f), 'utf8').replace(/url\(\s*["']?data:[^)]*\)|(?:href|src)="data:[^"]*"/g, '');
const AILLEURS = /(?:fonts\.(?:googleapis|gstatic|bunny)\.(?:com|net)|use\.typekit\.net|(?:fonts|static)\.cdnfonts\.com|use\.fontawesome\.com|kit\.fontawesome\.com)/, HOTE = /^(?:https?:)?\/\//;
// les robots (outils/) imitent ou refusent encore ces serveurs : ils ne sont pas publiés comme pages. Mais ce qui fabrique des pages compte.
const lus = tous.filter(f => /\.(html|css|m?js|py)$/.test(f) && !/(^|\/)vendor\/|\.min\.js$/.test(f) && (!/(^|\/)outils(-jeux)?\//.test(f) || /\.py$/.test(f)));
for (const f of lus) {
  const t = lire(f), m = AILLEURS.exec(t); ok(!m, f + ' : ' + (m && m[0]));
  if (/\.(html|css)$/.test(f)) {
    for (const x of t.matchAll(/<link\b[^>]*>/gi)) if (/rel=["']?(?:stylesheet|preload)/i.test(x[0]) && !(/preload/i.test(x[0]) && !/as=["']?(?:font|style)/i.test(x[0]))) { const u = (/href=["']?([^"'\s>]+)/i.exec(x[0]) || [])[1] || ''; ok(!HOTE.test(u) || /\.js$/.test(u), f + ' : style ou police d’ailleurs, ' + u.slice(0, 90)); }
    for (const x of t.matchAll(/@import\s+(?:url\()?\s*["']?([^"')\s;]+)/g)) ok(!HOTE.test(x[1]), f + ' : @import ' + x[1].slice(0, 90));
    for (const x of t.matchAll(/@font-face\s*\{[^}]*\}/g)) for (const u of x[0].matchAll(/url\(\s*["']?([^"')]+)/g)) ok(!HOTE.test(u[1]), f + ' : @font-face ' + u[1].slice(0, 90));
    for (const x of t.matchAll(/["'(]((?:\.\.?\/)+polices\/polices\.css)[^"')]*["')]/g)) ok(path.normalize(path.join(path.dirname(f), x[1])) === 'polices/polices.css', f + ' : ce chemin ne mène pas à polices/polices.css, ' + x[1]);
  }
}
const css = lire('polices/polices.css'), cites = [...css.matchAll(/url\(([^)]+)\)/g)].map(x => path.normalize(path.join('polices', x[1]))), faces = [...css.matchAll(/@font-face\s*\{[^}]*\}/g)];
for (const c of cites) ok(fs.existsSync(path.join(R, c)) && fs.readFileSync(path.join(R, c)).toString('latin1', 0, 4) === 'wOF2', 'polices.css : il manque ' + c);
for (const x of faces) { ok(/font-display: swap/.test(x[0]), 'polices.css : sans font-display: swap, ' + x[0].slice(0, 60)); const fam = /font-family: "([^"]+)"/.exec(x[0])[1]; ok(fs.existsSync(path.join(R, 'polices/LICENCE-' + fam.toLowerCase().replace(/ /g, '-') + '.txt')), fam + ' : sa licence manque dans polices/'); }
for (const f of tous.filter(f => /^polices\/.*\.woff2$/.test(f))) ok(cites.includes(f), f + ' : aucune ligne de polices.css ne s’en sert');
const fin = () => { console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0); };
if (!opt) fin(); else (async () => {
  const http = require('http'), T = { '.html': 'text/html', '.js': 'text/javascript', '.mjs': 'text/javascript', '.css': 'text/css', '.svg': 'image/svg+xml', '.json': 'application/json', '.woff2': 'font/woff2' }, veut = (opt.split('=')[1] || '').split(',').filter(Boolean);
  const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[path.extname(f)] || 'application/octet-stream' }); r.end(b); }); }); await new Promise(k => srv.listen(0, '127.0.0.1', k));
  const B = 'http://127.0.0.1:' + srv.address().port, nav = await require('playwright').chromium.launch(), file = tous.filter(f => /\.html$/.test(f) && !/(^|\/)outils(-jeux)?\//.test(f) && (!veut.length || veut.some(v => f === v || f.startsWith(v.replace(/\/?$/, '/')))));
  const un = async () => { for (let f; (f = file.shift());) {
    const c = await nav.newContext({ viewport: { width: 390, height: 844 } }), mal = new Set(); await c.route(u => u.origin !== B, r => { const q = r.request(), u = q.url(); if (/^(data|blob|about):/.test(u)) return r.continue(); if (/^https?:/.test(u) && !/\.js$/.test(u) && /^(font|stylesheet)$/.test(q.resourceType()) || AILLEURS.test(u)) mal.add(u.slice(0, 90)); return r.abort(); });
    const p = await c.newPage(); p.on('response', r => { if (r.status() >= 400 && /\.(woff2?|ttf)$|polices\.css/.test(r.url())) mal.add('introuvable : ' + r.url().slice(B.length)); });
    try { await p.goto(B + '/' + f, { waitUntil: 'load', timeout: 30000 }); await p.waitForTimeout(300); } catch (e) { mal.add(e.message.split('\n')[0].slice(0, 120)); } await c.close(); ok(!mal.size, f + ' : ' + [...mal].join(', '));
  } }; await Promise.all([un(), un(), un()]); await nav.close(); srv.close(); fin();
})();
