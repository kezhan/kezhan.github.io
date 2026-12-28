// node jeu-philo/outils/planche.js DOSSIER [id,id] : une planche d'images de toutes les étapes de toutes les questions, pour les regarder d'un coup. Rien n'est écrit dans le site.
'use strict';
const fs = require('fs'), path = require('path'), J = path.join(__dirname, '..'), D = require('../dessins.js'), X = require('../questions.js'), dos = process.argv[2] || '.', R = path.join(J, '..'), jouer = require('./gestes.js');
(async () => {
  const police = '@font-face{font-family:"Baloo 2";src:url(data:font/woff2;base64,' + fs.readFileSync(path.join(R, 'ile-des-jeux/lib/baloo2-latin.woff2')).toString('base64') + ');font-weight:400 800}svg text{font-family:"Baloo 2";font-weight:800}', n = await require('playwright').chromium.launch(), lots = [X.liste.slice(0, 6), X.liste.slice(6, 12), X.liste.slice(12)].map(l => process.argv[3] ? l.filter(x => process.argv[3].split(',').includes(x.id)) : l); fs.mkdirSync(dos, { recursive: true });
  await Promise.all(lots.map(async (l, i) => {
    const p = await n.newPage({ viewport: { width: 1650, height: 400 } }), s = l.map(x => { const e = x.init(); e.o = {}; const v = []; const vue = () => { D.fige = false; v.push('<svg viewBox="0 0 360 300">' + x.scene(e) + '</svg>'); }; x.etapes.forEach((q, k) => { if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); if (q.si) { if (!k || q.debut || q.ouvre) vue(); jouer(x, e, k, { dire() {}, bruit() {}, anime(ms, f) { f(0.5); f(1); } }); vue(); } else if (q.vue) vue(); }); return '<h3>' + x.id + '</h3><div>' + v.join('') + '</div>'; }).join('');
    await p.setContent('<style>body{margin:4px;font:14px sans-serif}h3{margin:2px}div{display:flex;flex-wrap:wrap;gap:4px}div svg{width:226px;height:189px;overflow:hidden;border:1px solid #999}' + police + '</style>' + D.defs() + s); await p.evaluate(() => document.fonts.ready); await p.screenshot({ path: path.join(dos, 'planche' + i + '.png'), fullPage: true });
  })); await n.close();
})();
