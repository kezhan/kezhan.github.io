// node joueurs/outils/pedagogies.js [DOSSIER] : la fiche des meilleures pédagogies. Les données (textes, adresses des jeux, sources notées), puis chaque matière sur téléphone, couché et tablette. Serveur : python3 -m http.server 8811
'use strict';
const { chromium } = require('playwright'), fs = require('fs'), path = require('path'), P = require('../pedagogies-liste.js'), R = path.join(__dirname, '../..'), DOS = process.argv[2] || '';
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
const M = [{ id: 'tout', fiches: P.GESTES }, ...P.MATIERES], T = M.flatMap(m => m.fiches), src = fs.readFileSync(R + '/outils-jeux/sources.md', 'utf8');
ok(new Set([...T, ...M].map(x => x.id)).size === T.length + M.length, 'un même nom deux fois');
for (const x of T) {
  ok([1, 2, 3].includes(x.preuve) && x.qui.length && x.jeux.length && x.src.length, x.id + ' : fiche incomplète');
  for (const c of ['nom', 'idee', 'dit', 'ici', 'maison']) ok(x[c] && x[c].length < 340 && !/\d ans et \d ans|\bundefined\b/.test(x[c]), x.id + ' : ' + c + ' ' + (x[c] || '').length);
  for (const [a] of x.jeux) { const f = path.join(R, 'joueurs', a); ok(fs.existsSync(a.endsWith('/') ? f + 'index.html' : f), x.id + ' : pas de jeu ' + a); }
  for (const [a, b] of x.src) { ok(a.startsWith('https://') && b, x.id + ' : source'); ok(src.includes(a), x.id + ' : source pas notée ' + a); }
}
(async () => {
  const b = await chromium.launch();
  for (const [w, h] of [[390, 844], [844, 390], [768, 1024], [1280, 800]]) {
    const p = await (await b.newContext({ viewport: { width: w, height: h } })).newPage(); p.on('pageerror', e => ok(false, e.message)); await p.goto('http://localhost:8811/joueurs/pedagogies.html');
    for (const m of M) {
      await p.click('[data-id="' + m.id + '"]'); ok(await p.locator('article').count() === m.fiches.length && p.url().endsWith('#' + m.id), w + ' ' + m.id);
      const s = await p.evaluate(() => { const r = []; if (document.documentElement.scrollWidth > innerWidth) r.push('trop large'); document.querySelectorAll('button, a, h1, h2, p').forEach(e => { const q = e.getBoundingClientRect(); if (q.width && (q.left < -1 || q.right > innerWidth + 1 || e.scrollWidth > e.clientWidth + 2)) r.push(e.textContent.slice(0, 30)); if (q.width && /^(A|BUTTON)$/.test(e.tagName) && q.height < 43) r.push('petit : ' + e.textContent.slice(0, 30)); }); return r; });
      ok(!s.length, w + ' ' + m.id + ' : ' + s.join(' | ')); if (DOS) await p.screenshot({ path: DOS + '/peda-' + w + '-' + m.id + '.png' });
    }
    await p.reload(); ok(await p.locator('[data-id="grandir"][aria-pressed="true"]').count() === 1, w + ' : l’adresse garde la matière'); await p.close();
  }
  await b.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
})();
