// Planches de contact de tous les modèles (gestes, chiffres, capitales, cursives, majuscules, mots) sur leurs lignes Seyès,
// avec le point de départ (vert), le numéro de chaque trait et une flèche de sens. Pour relire d'un coup d'œil ce qui est faux ou laid.
//   python3 -m http.server 8732      (depuis la racine du dépôt)
//   node jeu-ecriture/outils/planche.js [dossier de sortie] [adresse]
//   ZOOM=2 SEUL=minuscules node jeu-ecriture/outils/planche.js …   (un seul groupe, en plus grand)
const { chromium } = require('playwright');
const fs = require('fs');
const OUT = process.argv[2] || '/tmp/claude-0/s/990185323654/scratchpad/ecriture/planches';
const URL0 = process.argv[3] || 'http://127.0.0.1:8732/jeu-ecriture/';
const ZOOM = +process.env.ZOOM || 1, SEUL = process.env.SEUL || '';
fs.mkdirSync(OUT, { recursive: true });

(async () => {
  const b = await chromium.launch(), p = await b.newPage({ viewport: { width: 1600, height: 1000 }, deviceScaleFactor: 1 });
  await p.goto(URL0); await p.waitForFunction(() => window.Modeles);
  const groupes = await p.evaluate(() => {
    const M = window.Modeles, g = [];
    g.push(['gestes', Object.keys(M.GESTES).map(k => ['geste', k])]);
    g.push(['chiffres', '0123456789'.split('').map(k => ['chiffre', k])]);
    g.push(['capitales', 'ABCDEFGHIJKLMNOPQRSTUVWXYZÉÇ'.split('').map(k => ['cap', k])]);
    g.push(['minuscules', 'abcdefghijklmnopqrstuvwxyz'.split('').map(k => ['cur', k])]);
    g.push(['accents', 'éèêëàâîïôùûüç'.split('').map(k => ['cur', k])]);
    g.push(['majuscules', 'ABCDEFGHIJKLMNOPQRSTUVWXYZÉÀÇ'.split('').map(k => ['cur', k])]);
    const mots = []; M.ETAPES['7'].forEach(e => e.fiches.forEach(f => { if (f.txt.length > 1 && mots.indexOf(f.txt) < 0) mots.push(f.txt); }));
    g.push(['mots', mots.concat(['Zoé', 'Jean-Luc', 'Kezhan', 'Noël', 'fille', 'boxe', 'quatre', 'zèbre', 'whisky', 'bébé', 'objet', 'vous']).map(k => ['cur', k])]);
    g.push(['prenoms-capitales', ['ZOÉ', 'JEAN-LUC', 'FRANÇOIS', 'KEZHAN'].map(k => ['caps', k])]);
    return g;
  });
  for (const [nom, liste] of groupes) {
    if (SEUL && nom !== SEUL) continue;
    await p.evaluate(({ liste, nom, ZOOM }) => {
      const M = window.Modeles, grand = nom === 'mots' || nom === 'prenoms-capitales' || nom === 'gestes';
      let h = '<style>body{margin:0;background:#fff;font:700 15px sans-serif;display:flex;flex-wrap:wrap;gap:6px;padding:6px}figure{margin:0;border:1px solid #ccd;background:#fffdf6}figcaption{padding:1px 6px;color:#334}svg{display:block}</style>';
      liste.forEach(([genre, id]) => {
        const f = M.fiche(genre, id), cur = genre === 'cur', m = 40, haut = Math.min(f.haut, -300) - 60, bas = Math.max(f.bas, cur ? 200 : 0) + 40, ech = (grand ? 0.42 : 0.55) * ZOOM;
        let s = '<figure><svg width="' + Math.round((f.l + 2 * m) * ech) + '" height="' + Math.round((bas - haut) * ech) + '" viewBox="' + (-m) + ' ' + haut + ' ' + (f.l + 2 * m) + ' ' + (bas - haut) + '">';
        for (let y = Math.ceil(haut / 100) * 100; y <= bas; y += 100) s += '<line x1="' + (-m) + '" x2="' + (f.l + m) + '" y1="' + y + '" y2="' + y + '" stroke="' + (y === 0 ? '#5566e0' : y % 400 === 0 ? '#98a4ea' : '#cfd5f7') + '" stroke-width="' + (y === 0 ? 4 : 2) + '"/>';
        if (f.decor && nom === 'gestes') s += '<g opacity=".5">' + f.decor + '</g>';
        f.traits.forEach((t, i) => {
          const P = t.pts;
          if (P.length < 2) { s += '<circle cx="' + P[0].x + '" cy="' + P[0].y + '" r="8" fill="#1f2f9c"/>'; }
          else {
            s += '<path d="M' + P.map(q => q.x.toFixed(1) + ' ' + q.y.toFixed(1)).join('L') + '" fill="none" stroke="' + (t.g === 'ap' ? '#b0306a' : '#1f2f9c') + '" stroke-width="' + (cur ? 9 : 13) + '" stroke-linecap="round" stroke-linejoin="round"/>';
            for (let j = Math.min(P.length - 2, 10); j < P.length - 2; j += 45) { const a = P[Math.max(0, j - 2)], c = P[Math.min(P.length - 1, j + 2)], an = Math.atan2(c.y - a.y, c.x - a.x) * 180 / Math.PI; s += '<path d="M-9 -7L3 0L-9 7" fill="none" stroke="#f0902a" stroke-width="4" transform="translate(' + P[j].x + ' ' + P[j].y + ') rotate(' + an + ')"/>'; }
          }
          s += '<circle cx="' + P[0].x + '" cy="' + P[0].y + '" r="9" fill="#2fa36b" stroke="#fff" stroke-width="2"/><text x="' + (P[0].x - 16) + '" y="' + (P[0].y - 12) + '" font-size="26" fill="#c0392b">' + (i + 1) + '</text>';
        });
        h += s + '</svg><figcaption>' + id + '</figcaption></figure>';
      });
      document.head.innerHTML = ''; document.body.removeAttribute('data-ecran'); document.body.innerHTML = h;
    }, { liste, nom, ZOOM });
    await p.screenshot({ path: OUT + '/' + nom + '.png', fullPage: true });
    console.log('planche', OUT + '/' + nom + '.png');
    await p.goto(URL0); await p.waitForFunction(() => window.Modeles);
  }
  await b.close();
})();
