// node outils/planche.js : une planche de tous les dessins, pour les relire d'un coup d'œil (planche.html, à ouvrir dans un navigateur)
global.window = {}; require('../dessins.js'); var D = window.Dessins, fs = require('fs'), path = require('path');
var h = '<meta charset="utf-8"><style>body{font:11px sans-serif;display:flex;flex-wrap:wrap;gap:6px;background:#fdf0dc}div{width:92px;text-align:center}svg{width:92px;height:92px;background:#fff;border-radius:8px}</style>';
Object.keys(D.G).forEach(function (k) { h += '<div>' + D.un(k) + k + '</div>'; });
['noe', 'mila', 'papa', 'maman', 'mamie', 'chat'].forEach(function (q) { ['joie', 'oups'].forEach(function (m) { h += '<div>' + D.svg(D.tete(q, m)) + q + ' ' + m + '</div>'; }); });
[{}, { slip: 1, tshirt: 1, pantalon: 1, chaussettes: 1, chaussures: 1 }, { slip: 1, tshirt: 1, pantalon: 1, pull: 1, manteau: 1, bottes: 1, bonnet: 1, echarpe: 1, gants: 1 }, { slip: 1, tshirt: 1, pantalon: 1, impermeable: 1, bottes: 1 }, { slip: 1, tshirt: 1, short: 1, sandales: 1, chapeau: 1, lunettesSoleil: 1 }, { maillot: 1 }].forEach(function (p, i) { h += '<div>' + D.svg(D.noe(p, i % 2 ? 'joie' : ''), '0 0 100 150') + 'noe ' + i + '</div>'; });
Object.keys(D.GESTES).forEach(function (o) { D.GESTES[o].forEach(function (g, i) { h += '<div style="width:150px">' + D.svg(g, '0 0 120 100').replace('<svg', '<svg style="width:150px;height:125px"') + o + ' ' + i + '</div>'; }); });
fs.writeFileSync(process.argv[2] || path.join(__dirname, 'planche.html'), h);
