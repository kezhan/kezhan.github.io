// node jeu-frise/outils/images.js : l'aperçu (640 × 360), fait avec les dessins du jeu. La maquette de l'accueil vient de : node jeux/outils/maquettes.js jeu-frise.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), D = require('../dessins.js');
const cadre = (s, x, y, l) => s.replace('<svg ', '<svg x="' + x + '" y="' + y + '" width="' + l + '" height="' + l + '" ').replace(/ class="[^"]*"/, '');
const FONDS = ['#a8c4ee', '#f4c874', '#f1a493', '#a4da98', '#93d5db'];
(async () => {
  const n = await require('playwright').chromium.launch(), p = await n.newPage({ viewport: { width: 640, height: 360 } });
  const bandes = FONDS.map((f, i) => D.r(0, i * 72, 640, 72, 0, f, D.S)).join('');
  const choix = ['neander', 'hippo', 'boussole', 'caral', 'moai', 'gutenberg', 'nok', 'vague', 'statue', 'radeau'];
  const cases = choix.map((id, i) => { const x = 288 + (i > 4 ? 232 : 0), y = (i % 5) * 72 + 5; return D.r(x, y, 92, 62, 14, 'rgba(255,252,244,.92)', D.S) + cadre(D.petit(id), x + 17, y + 2, 58); }).join('');
  const fil = D.t('M176 250C250 330 300 30 402 60S470 330 520 300S610 90 650 40', 13, '#2b3358') + D.t('M176 250C250 330 300 30 402 60S470 330 520 300S610 90 650 40', 8, '#e8423f');
  await p.setContent('<style>body{margin:0;overflow:hidden}</style>' + D.defs() + '<svg width="640" height="360" viewBox="0 0 640 360" style="display:block">' + bandes + fil + cases + cadre(D.pelote('bravo'), 6, 74, 250) + '</svg>');
  fs.writeFileSync(path.join(R, 'jeux/apercus/jeu-frise.jpg'), await p.screenshot({ type: 'jpeg', quality: 86 }));
  await n.close();
})();
