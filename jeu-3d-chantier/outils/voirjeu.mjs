// Captures de missions, plusieurs à la fois : node outils/voirjeu.mjs dossier W H "age=4&m=2" "age=4&m=3@20" ...  (@20 : 20 s de jeu sans rien faire)
import { page, base, fin } from './navigateur.mjs';
const [, , dossier, W, H, ...L] = process.argv;
await Promise.all(L.map(async s => {
  const [q, sec] = s.split('@'), nom = q.replace(/[^a-z0-9]+/gi, '_') || 'accueil', p = await page(+W, +H);
  p.on('console', m => { if (!/GPU stall|too many warn/.test(m.text())) console.log(nom, 'console', m.text()); }); p.on('pageerror', e => console.log(nom, 'ERREUR', e.message, (e.stack || '').split('\n').slice(1, 3).join(' ')));
  try {
    await p.goto(base + '?beau&' + q); await p.waitForFunction('window.__jeu && __jeu.etat().ecran !== "charge"', null, {timeout: 60000}); await p.waitForFunction('__jeu.M.images > 3', null, {timeout: 30000});
    await p.evaluate(s => { const M = __jeu.M; for (let i = 0; i < 40 + s * 30; i++) { const m = __jeu.mission(); if (m && !__jeu.etat().bloque) m.tic(1 / 30); M.maj(1 / 30); } }, +(sec || 0)); await p.waitForTimeout(1500);
    await p.screenshot({path: `${dossier}/${nom}_${W}.png`, timeout: 60000}); const e = await p.evaluate(() => __jeu.etat()); console.log(nom, 'appels', e.appels, 'tri', e.tri, 'ips', e.ips.toFixed(1));
  } catch (e) { console.log(nom, 'RATE', e.message.split('\n')[0]); }
  await p.close();
})); await fin();
