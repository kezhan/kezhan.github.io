// node jeu-defi/outils/images.js : l'aperçu (640 × 360) et la maquette de l'accueil (300 × 260, fond transparent), faits avec les images des défis.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), D = require('../dessins.js'), B = D.boite;
const police = '<style>@font-face{font-family:"Baloo 2";src:url(data:font/woff2;base64,' + fs.readFileSync(path.join(R, 'ile-des-jeux/lib/baloo2-latin.woff2')).toString('base64') + ');font-weight:400 800}body{margin:0;overflow:hidden;background:transparent}svg{display:block}svg text{font-family:"Baloo 2"}</style>';
let n = 0;
// une image de défi, sur une carte blanche un peu penchée
const carte = (id, x, y, l, a) => { const h = l * 2 / 3, k = 'k' + ++n; return '<g transform="translate(' + x + ' ' + y + ') rotate(' + a + ')">' + B.r(-l / 2 - 5, -h / 2 - 2, l + 14, h + 14, 16, 'rgba(10,40,60,.3)') + B.r(-l / 2 - 8, -h / 2 - 8, l + 16, h + 16, 16, '#fffaf0') + '<clipPath id="' + k + '"><rect x="' + -l / 2 + '" y="' + -h / 2 + '" width="' + l + '" height="' + h + '" rx="10"/></clipPath><g clip-path="url(#' + k + ')">' + D.scene(id).replace('<svg ', '<svg x="' + -l / 2 + '" y="' + -h / 2 + '" width="' + l + '" height="' + h + '" ') + '</g></g>'; };
// l'éphéméride : un jour, un défi
const jour = (x, y, s, a) => B.g(x, y, s, a, B.r(-37, -39, 80, 88, 11, 'rgba(10,40,60,.3)') + B.r(-40, -44, 80, 88, 11, '#fffaf0') + '<path d="M-40-33Q-40-44-29-44H29Q40-44 40-33V-20H-40Z" fill="#e2543b"/>' + B.c(-20, -44, 5, '#8d97ac') + B.c(20, -44, 5, '#8d97ac') + B.etoile(0, 13, 23, '#ffb629'));
(async () => {
  const nav = await require('playwright').chromium.launch(), p = await nav.newPage({ viewport: { width: 640, height: 360 } });
  await p.setContent(police + '<svg width="640" height="360" viewBox="0 0 640 360">' + B.r(0, 0, 640, 360, 0, '#2f7a9a') + B.c(320, 180, 290, 'rgba(255,255,255,.08)') + B.c(320, 180, 190, 'rgba(255,255,255,.08)') + carte('lune', 122, 98, 212, -7) + carte('pomme', 520, 96, 212, 6) + carte('merci', 116, 270, 204, 5) + carte('coeur', 528, 268, 204, -5) + carte('verres', 320, 190, 288, 0) + jour(320, 62, 0.95, -4) + '</svg>');
  await p.evaluate(() => document.fonts.load('800 20px "Baloo 2"'));
  fs.writeFileSync(path.join(R, 'jeux/apercus/jeu-defi.jpg'), await p.screenshot({ type: 'jpeg', quality: 86 }));
  await p.setViewportSize({ width: 300, height: 260 });
  await p.setContent(police + '<svg width="300" height="260" viewBox="0 0 300 260">' + B.e(150, 212, 136, 42, '#e8c98a') + B.e(150, 204, 136, 42, '#ffeab4') + B.e(150, 198, 124, 37, '#5cb04c') + B.e(150, 194, 124, 37, '#8fdc79') + carte('verres', 168, 104, 214, 4) + jour(62, 160, 1.02, -8) + '</svg>');
  const b = (await p.screenshot({ omitBackground: true })).toString('base64'), u = await p.evaluate(async b => { const i = new Image(); i.src = 'data:image/png;base64,' + b; await i.decode(); const c = document.createElement('canvas'); c.width = 300; c.height = 260; c.getContext('2d').drawImage(i, 0, 0); return c.toDataURL('image/webp', 0.88); }, b);
  if (process.argv[2]) fs.writeFileSync(process.argv[2], Buffer.from(b, 'base64')); fs.writeFileSync(path.join(R, 'jeux/monde/jeu-defi.webp'), Buffer.from(u.split(',')[1], 'base64')); await nav.close();
})();
