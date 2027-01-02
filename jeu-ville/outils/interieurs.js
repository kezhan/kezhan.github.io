/* Every furnished shop and every real-life place: from the door one can walk to the seller, to each framed game and to the table, and the room stays light. node jeu-ville/outils/interieurs.js --url http://localhost:8140/jeu-ville/ */
const { chromium } = require('playwright'); const url = process.argv[process.argv.indexOf('--url') + 1];
(async () => {
  const b = await chromium.launch(), p = await b.newPage(); let mal = 0; await p.goto(url + 'index.html?vide'); 
  const r = await p.evaluate(async base => {
    const { boutique, INTERIEURS } = await import(base + 'boutiques.js?v=4'), { COMMERCES } = await import(base + 'commerces.js?v=2'); const res = [];
    for (const g of Object.keys(COMMERCES)) { const t0 = performance.now(), B = boutique(g, [{ image: '../joueurs/heros/x.webp' }, { image: '../joueurs/heros/x.webp' }], x => x), ms = performance.now() - t0, S = B.S, pas = .2, vu = new Set(), f = [[0, -5]]; vu.add('0,-5');
      while (f.length) { const [i, j] = f.pop(); for (const [a, c] of [[1, 0], [-1, 0], [0, 1], [0, -1]]) { const k = (i + a) + ',' + (j + c); if (!vu.has(k) && S.passe(i * pas, j * pas, 0, (i + a) * pas, (j + c) * pas, .35)) { vu.add(k); f.push([i + a, j + c]); } } }
      const pres = (x, z, d) => [...vu].some(k => { const [i, j] = k.split(','); return Math.hypot(i * pas - x, j * pas - z) < d; }); let tri = 0, dessins = 0; B.scene.traverse(o => { if (o.isMesh) { dessins++; tri += (o.geometry.index ? o.geometry.index.count : o.geometry.attributes.position.count) / 3; } });
      res.push({ g, fait: !!INTERIEURS[g], depart: vu.size, vendeur: pres(B.parle.x, B.parle.z, 1.6), jeux: B.cadres.every(q => pres(q.x, q.z, 2.3)), table: pres(B.table.x, B.table.z, 1.75), tri: Math.round(tri / 1000), dessins, ms: Math.round(ms) }); B.fermer(); }
    // the real-life places: the guide, the easel and every picture within reach, and the middle furnished
    const { lieu } = await import(base + 'lieux3d.js?v=3'), { LIEUX } = await import(base + 'lieux.js?v=1');
    for (const g of Object.keys(LIEUX)) { if (g === 'chezmoi') continue; const t0 = performance.now(), B = lieu(g, Array(6).fill({ image: '../joueurs/heros/x.webp', titre: 'x' }), x => x), ms = performance.now() - t0, S = B.S, pas = .2, vu = new Set(['0,-7']), f = [[0, -7]];
      while (f.length) { const [i, j] = f.pop(); for (const [a, c] of [[1, 0], [-1, 0], [0, 1], [0, -1]]) { const k = (i + a) + ',' + (j + c); if (!vu.has(k) && S.passe(i * pas, j * pas, 0, (i + a) * pas, (j + c) * pas, .35)) { vu.add(k); f.push([i + a, j + c]); } } }
      const pres = (x, z, d) => [...vu].some(k => { const [i, j] = k.split(','); return Math.hypot(i * pas - x, j * pas - z) < d; }); let tri = 0, dessins = 0; B.scene.traverse(o => { if (o.isMesh) { dessins++; tri += (o.geometry.index ? o.geometry.index.count : o.geometry.attributes.position.count) / 3; } });
      res.push({ g, fait: B.milieu, depart: vu.size, vendeur: pres(B.guide.x, B.guide.z, 1.6), jeux: B.cadres.every(q => pres(q.x, q.z, 2)), table: pres(B.sortie.x, B.sortie.z, .9), tri: Math.round(tri / 1000), dessins, ms: Math.round(ms) }); B.fermer(); }
    return res; }, url);
  for (const q of r) { const l = []; if (q.depart < 60) l.push('on ne bouge pas'); if (!q.vendeur) l.push('le vendeur est hors d’atteinte'); if (!q.jeux) l.push('un jeu est hors d’atteinte'); if (!q.table) l.push('la table est hors d’atteinte'); if (!q.fait) l.push('le milieu est vide'); if (q.tri > 160) l.push('trop lourd'); mal += l.length; console.log((l.length ? '✗ ' : '✓ ') + q.g + (q.fait ? '' : ' (salle commune)') + ' : ' + q.tri + ' k triangles, ' + q.dessins + ' dessins, ' + q.ms + ' ms' + (l.length ? ' — ' + l.join(', ') : '')); }
  await b.close(); console.log(mal ? mal + ' souci(s).' : 'Aucun souci.'); process.exit(mal ? 1 : 0);
})();
