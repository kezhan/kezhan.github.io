// node jeu-terre/outils/images.js : l'aperçu (640 × 360) et la maquette de l'accueil (300 × 260, fond transparent), faits avec les dessins du jeu.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), D = require('../dessins.js');
const galet = (x, y, l) => D.galet('bravo').replace('<svg ', '<svg x="' + x + '" y="' + y + '" width="' + l + '" height="' + l + '" ');
const rayon = [[0, 'une seconde'], [1, 'un an'], [2, 'un milliard d’années']];
(async () => {
  const n = await require('playwright').chromium.launch(), p = await n.newPage({ viewport: { width: 640, height: 360 } });
  const regle = D.r(214, 298, 402, 40, 20, '#fffaf0', D.S) + D.t('M240 318H590', 8, '#5aa7e6') + D.t('M420 318H590', 8, '#ff7a4d') + rayon.map(q => D.c(240 + q[0] * 175, 318, 6, '#2b3358')).join('') + D.c(484, 318, 17, '#e8423f', D.S) + D.c(478, 312, 5, 'rgba(255,255,255,.7)');
  await p.setContent('<style>body{margin:0;overflow:hidden}</style>' + D.defs() + '<svg width="640" height="360" viewBox="0 0 640 360" style="display:block">' + D.r(0, 0, 640, 360, 0, 'url(#tNuit)') + D.etoiles(4, 80) + '<clipPath id="jour"><path d="M0 0H292Q232 180 262 360H0Z"/></clipPath><g clip-path="url(#jour)"><g transform="translate(-60 -62) scale(1.4)">' + D.decors[5]() + '</g></g>' + D.t('M292-4Q232 180 262 364', 7, '#fffaf0') + D.coupe(448, 152, 122) + regle + galet(18, 164, 186) + '</svg>');
  fs.writeFileSync(path.join(R, 'jeux/apercus/jeu-terre.jpg'), await p.screenshot({ type: 'jpeg', quality: 86 }));
  await p.setViewportSize({ width: 300, height: 260 });
  await p.setContent('<style>body{margin:0;overflow:hidden;background:transparent}</style>' + D.defs() + '<svg width="300" height="260" viewBox="0 0 300 260" style="display:block"><ellipse cx="150" cy="212" rx="136" ry="42" fill="#e8c98a"/><ellipse cx="150" cy="204" rx="136" ry="42" fill="#ffeab4"/><ellipse cx="150" cy="198" rx="124" ry="37" fill="#5cb04c"/><ellipse cx="150" cy="194" rx="124" ry="37" fill="#8fdc79"/>' + D.p('M128 214L144 178H188L204 214Z', '#9a5a2a', D.S) + D.coupe(166, 104, 84) + galet(14, 130, 102) + '</svg>');
  const b = (await p.screenshot({ omitBackground: true })).toString('base64'), u = await p.evaluate(async b => { const i = new Image(); i.src = 'data:image/png;base64,' + b; await i.decode(); const c = document.createElement('canvas'); c.width = 300; c.height = 260; c.getContext('2d').drawImage(i, 0, 0); return c.toDataURL('image/webp', 0.88); }, b);
  fs.writeFileSync(path.join(R, 'jeux/monde/jeu-terre.webp'), Buffer.from(u.split(',')[1], 'base64')); await n.close();
})();
