// node jeu-carnet-musique/outils/images.js : l'aperçu (640 × 360) et la maquette de l'accueil (300 × 260, fond transparent), faits avec les dessins du jeu.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), D = require('../dessins.js');
const NOTES = ['28', '31', '33', '35', '33'].map(id => ({ id })), feuille = D.portee({ cle: 'sol', L: 420, g: 20, haut: 1.6, bas: 1.2, notes: NOTES });
const style = '<style>body{margin:0;overflow:hidden}.portee .ligne{stroke:#3b2b4a;stroke-width:2.2;fill:none}.portee .cle path{stroke:#3b2b4a;stroke-width:3.2;fill:none;stroke-linecap:round;stroke-linejoin:round}.portee .hampe{stroke:#3b2b4a;fill:none}.portee .tete{fill:#3b2b4a}</style>';
const pose = (svg, x, y, l, h) => svg.replace('<svg ', '<svg x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" ');
const carnet = (x, y, k) => '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')"><rect x="6" y="8" width="300" height="166" rx="14" fill="#3b2b4a" opacity=".18"/><rect width="300" height="166" rx="14" fill="#b04b9c"/><rect x="10" y="8" width="280" height="150" rx="8" fill="#fff8ea"/><path d="M14 8V158" stroke="#e8c98a" stroke-width="3"/>' + pose(feuille, 24, 14, 258, 136) + '</g>';
(async () => {
  const n = await require('playwright').chromium.launch(), p = await n.newPage({ viewport: { width: 640, height: 360 } });
  await p.setContent(style + (D.defs ? D.defs() : '') + '<svg width="640" height="360" viewBox="0 0 640 360" style="display:block">' + pose(D.chambre(), 0, 0, 640, 360).replace(/preserveAspectRatio="[^"]*"/, '').replace('<svg ', '<svg preserveAspectRatio="xMidYMid slice" ') + carnet(292, 84, 1.06) + pose(D.tempo('content'), 40, 44, 236, 300) + '</svg>');
  fs.writeFileSync(path.join(R, 'jeux/apercus/jeu-carnet-musique.jpg'), await p.screenshot({ type: 'jpeg', quality: 86 }));
  await p.setViewportSize({ width: 300, height: 260 });
  await p.setContent(style.replace('margin:0', 'margin:0;background:transparent') + (D.defs ? D.defs() : '') + '<svg width="300" height="260" viewBox="0 0 300 260" style="display:block"><ellipse cx="150" cy="212" rx="136" ry="42" fill="#e8c98a"/><ellipse cx="150" cy="204" rx="136" ry="42" fill="#ffeab4"/><ellipse cx="150" cy="198" rx="124" ry="37" fill="#5cb04c"/><ellipse cx="150" cy="194" rx="124" ry="37" fill="#8fdc79"/>' + carnet(104, 92, 0.56) + pose(D.tempo('content'), 22, 34, 138, 178) + '</svg>');
  const b = (await p.screenshot({ omitBackground: true })).toString('base64'), u = await p.evaluate(async b => { const i = new Image(); i.src = 'data:image/png;base64,' + b; await i.decode(); const c = document.createElement('canvas'); c.width = 300; c.height = 260; c.getContext('2d').drawImage(i, 0, 0); return c.toDataURL('image/webp', 0.88); }, b);
  fs.writeFileSync(path.join(R, 'jeux/monde/jeu-carnet-musique.webp'), Buffer.from(u.split(',')[1], 'base64')); await n.close();
})();
