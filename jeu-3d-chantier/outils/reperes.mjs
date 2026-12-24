// Mission « Lire le plan » : la baraque et le grand arbre doivent rester visibles, dans les quatre sens de la vue.   node outils/reperes.mjs [dossier]
import { page, base, fin } from './navigateur.mjs';
let rates = 0; const D = process.argv[2];
await Promise.all([[1180, 820], [820, 1180], [844, 390], [390, 844]].map(async ([W, H]) => {
  const p = await page(W, H); await p.goto(base + '?tout&q=mini&age=7&m=1'); await p.waitForFunction('window.__jeu && __jeu.etat().ecran === "jeu"', null, {timeout: 60000}); await p.waitForTimeout(900);
  for (const az of [0, 180, 90, 270]) {
    const r = await p.evaluate(az => { const M = __jeu.M, V = M.T.Vector3; if (az) { M.cadrer({az, l: innerHeight > innerWidth ? (az % 180 ? 26 : 38) : az % 180 ? 26 : 39, h: az % 180 ? 33 : 20}, true); } for (let i = 0; i < 90; i++) M.maj(1 / 30); M.rendre(); const o = {}; for (const [n, x, y, z] of [['arbre', 15.6, 2.4, -7], ['baraque', -16.6, 1.3, 7.6]]) { const e = M.ecran(new V(x, y, z)), q = document.elementFromPoint(e.x, e.y); o[n] = !!q && q.id === 'toile' ? 1 : Math.round(e.x) + ',' + Math.round(e.y) + ' ' + (q && (q.id || q.tagName)); } return o; }, az);
    const ok = r.arbre === 1 && r.baraque === 1; if (!ok) rates++; console.log(ok ? 'bon  ' : 'RATÉ ', W + 'x' + H, az + '°', ok ? '' : JSON.stringify(r)); if (D) await p.screenshot({path: `${D}/rep_${W}_${az}.png`});
  } await p.close();
})); await fin(); process.exit(rates ? 1 : 0);
