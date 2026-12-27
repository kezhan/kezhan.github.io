// node jeu-terre/outils/images.js : l'aperçu (640 × 360), fait avec les dessins du jeu. La maquette de l'accueil vient de : node jeux/outils/maquettes.js jeu-terre.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), D = require('../dessins.js');
const galet = (x, y, l) => D.galet('bravo').replace('<svg ', '<svg x="' + x + '" y="' + y + '" width="' + l + '" height="' + l + '" ');
const rayon = [[0, 'une seconde'], [1, 'un an'], [2, 'un milliard d’années']];
(async () => {
  const n = await require('playwright').chromium.launch(), p = await n.newPage({ viewport: { width: 640, height: 360 } });
  const regle = D.r(214, 298, 402, 40, 20, '#fffaf0', D.S) + D.t('M240 318H590', 8, '#5aa7e6') + D.t('M420 318H590', 8, '#ff7a4d') + rayon.map(q => D.c(240 + q[0] * 175, 318, 6, '#2b3358')).join('') + D.c(484, 318, 17, '#e8423f', D.S) + D.c(478, 312, 5, 'rgba(255,255,255,.7)');
  await p.setContent('<style>body{margin:0;overflow:hidden}</style>' + D.defs() + '<svg width="640" height="360" viewBox="0 0 640 360" style="display:block">' + D.r(0, 0, 640, 360, 0, 'url(#tNuit)') + D.etoiles(4, 80) + '<clipPath id="jour"><path d="M0 0H292Q232 180 262 360H0Z"/></clipPath><g clip-path="url(#jour)"><g transform="translate(-60 -62) scale(1.4)">' + D.decors[5]() + '</g></g>' + D.t('M292-4Q232 180 262 364', 7, '#fffaf0') + D.coupe(448, 152, 122) + regle + galet(18, 164, 186) + '</svg>');
  fs.writeFileSync(path.join(R, 'jeux/apercus/jeu-terre.jpg'), await p.screenshot({ type: 'jpeg', quality: 86 }));
  await n.close();
})();
