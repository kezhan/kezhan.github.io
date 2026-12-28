// node jeu-grandes-oeuvres/outils/vignettes.js : refait les petites images (jeu-grandes-oeuvres/vignettes/) : mur-….webp pour le mur de l'accueil, ….webp (240 x 200) pour l'univers. À relancer quand « mur » change dans oeuvres.js.
'use strict';
const fs = require('fs'), path = require('path'), C = require('../../outils-jeux/tous.js'), Z = path.join(__dirname, '../vignettes'), L = require('../oeuvres.js').L;
(async () => {
  const s = await C.serveur(), n = await require('playwright').chromium.launch(), p = await n.newPage(), base = 'http://127.0.0.1:' + s.address().port + '/jeu-grandes-oeuvres/'; fs.mkdirSync(Z, { recursive: true }); await p.goto(base); let poids = 0;
  for (const o of L) {
    const l = await p.evaluate(async o => {
      const im = new Image(); im.src = o.img; await im.decode(); const k = im.naturalWidth / 1000, m = o.mur;
      const coupe = (L, H, q) => { const r = L / H; let w = m[2] - m[0], h = m[3] - m[1], x = m[0], y = m[1]; if (w / h > r) { x += (w - h * r) / 2; w = h * r; } else { y += (h - w / r) * 0.12; h = w / r; } const c = document.createElement('canvas'); c.width = L; c.height = H; const z = c.getContext('2d'); z.imageSmoothingQuality = 'high'; z.drawImage(im, x * k, y * k, w * k, h * k, 0, 0, L, H); return c.toDataURL('image/webp', q); };
      const r = Math.max(0.74, Math.min(1.5, (m[2] - m[0]) / (m[3] - m[1]))); return [coupe(Math.round(420 * r), 420, 0.78), coupe(240, 200, 0.8)];
    }, o);
    [['mur-' + o.id, l[0]], [o.id, l[1]]].forEach(([f, u]) => { const b = Buffer.from(u.split(',')[1], 'base64'); poids += b.length; fs.writeFileSync(path.join(Z, f + '.webp'), b); });
  }
  await n.close(); s.close(); console.log(L.length + ' œuvres, ' + Math.round(poids / 1024) + ' Ko');
})();
