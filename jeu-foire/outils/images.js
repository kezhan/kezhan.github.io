// node jeu-foire/outils/images.js : l'aperçu (640 × 360) et la maquette de l'accueil (300 × 260, fond transparent), faits avec les dessins du jeu. La planche à billes montre un vrai tirage (graine fixe).
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), D = require('../dessins.js'), P = require('../calculs.js'); P.source = P.alea(4);
const X = require('../experiences.js').liste.find(x => x.id === 'galton'), l = P.fois(1000, () => P.somme(P.bille(8))), e = { l, vu: 1000, k: 0.6, w: 0.2, neuf: P.fois(16, () => P.bille(8)), o: {}, chemins: false };
const pose = (x, y, L) => D.domino('bravo').replace('<svg ', '<svg x="' + x + '" y="' + y + '" width="' + L + '" height="' + Math.round(L * 146 / 168) + '" '), S = D.S;
(async () => {
  const n = await require('playwright').chromium.launch(), p = await n.newPage({ viewport: { width: 640, height: 360 } });
  await p.setContent('<style>body{margin:0;overflow:hidden}</style>' + D.defs() + '<svg width="640" height="360" viewBox="0 0 640 360" style="display:block"><g transform="translate(236 34) scale(1.04)">' + X.scene(e) + '</g>' + pose(-6, 88, 270) + D.de(64, 322, 1.15, 5, -10) + D.piece(196, 326, 26, 1) + '</svg>');
  fs.writeFileSync(path.join(R, 'jeux/apercus/jeu-foire.jpg'), await p.screenshot({ type: 'jpeg', quality: 86 }));
  await p.setViewportSize({ width: 300, height: 260 });
  let i, toit = ''; for (i = 0; i < 5; i++) toit += D.p('M' + i * 32 + ' 0H' + (i + 1) * 32 + 'V22a16 12 0 0 1 -32 0Z', i % 2 ? '#fff' : D.ROUGE, D.S2);
  const etal = '<g transform="translate(118 62)">' + D.r(4, 10, 8, 130, 2, '#8d4c1c', D.S2) + D.r(148, 10, 8, 130, 2, '#8d4c1c', D.S2) + D.r(10, 14, 140, 100, 4, 'url(#fPapier)', D.S2) + D.barres(P.fois(9, k => P.compte(l, k)), { x0: 26, x1: 134, y: 108, h: 72, tons: [D.OR] }) + toit + D.p('M-4 0H164V-9H-4Z', '#b52a2f', D.S2) + D.r(-2, 112, 164, 32, 5, 'url(#fBois)', S) + '</g>';
  await p.setContent('<style>body{margin:0;overflow:hidden;background:transparent}</style>' + D.defs() + '<svg width="300" height="260" viewBox="0 0 300 260" style="display:block"><ellipse cx="150" cy="212" rx="136" ry="42" fill="#e8c98a"/><ellipse cx="150" cy="204" rx="136" ry="42" fill="#ffeab4"/><ellipse cx="150" cy="198" rx="124" ry="37" fill="#5cb04c"/><ellipse cx="150" cy="194" rx="124" ry="37" fill="#8fdc79"/>' + etal + D.de(236, 218, 0.7, 5, 12) + pose(4, 84, 148) + '</svg>');
  const b = (await p.screenshot({ omitBackground: true })).toString('base64'), u = await p.evaluate(async b => { const i = new Image(); i.src = 'data:image/png;base64,' + b; await i.decode(); const c = document.createElement('canvas'); c.width = 300; c.height = 260; c.getContext('2d').drawImage(i, 0, 0); return c.toDataURL('image/webp', 0.88); }, b);
  fs.writeFileSync(path.join(R, 'jeux/monde/jeu-foire.webp'), Buffer.from(u.split(',')[1], 'base64')); await n.close();
})();
