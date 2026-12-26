// Le début, sans joueur : node joueurs/outils/debut.js [--captures DOSSIER] (site servi sur http://localhost:8123)
// Chaque jeu à deux portes n'en montre qu'une, « Jouer », qui mène à « Qui joue ? » ; l'âge et le niveau de début choisis ouvrent la bonne série ; « Jouer sans joueur » garde les deux portes.
'use strict';
const fs = require('fs'), path = require('path'), { chromium } = require('playwright'), U = 'http://localhost:8123/', racine = path.join(__dirname, '..', '..');
const i0 = process.argv.indexOf('--captures'), D = i0 > 0 ? process.argv[i0 + 1] : ''; let n = 0, faux = 0; const ok = (v, q) => { n++; if (!v) { faux++; console.log('  ! ' + q); } };
const PORTE = q => ':is(.ages,.portes,.choix,#ages,#portes)>:is([data-age="' + q + '"],#age' + q + ')';
(async () => {
  const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }); if (D) fs.mkdirSync(D, { recursive: true });
  const jeux = fs.readdirSync(racine).filter(d => /^jeu-/.test(d) && fs.existsSync(path.join(racine, d, 'index.html'))), sans = []; let file = jeux.slice();
  await Promise.all([1, 2, 3, 4].map(async () => { for (let d; (d = file.shift());) {
    const c = await nav.newContext({ viewport: { width: 1024, height: 768 }, hasTouch: true }), p = await c.newPage(); p.on('pageerror', e => ok(false, d + ' erreur ' + e.message));
    try {
      await p.goto(U + d + '/?accueil=1', { waitUntil: 'load' }); const la = await p.waitForSelector(PORTE(7), { state: 'attached', timeout: 15000 }).catch(() => null); if (!la) { sans.push(d); await c.close(); continue; }
      await p.waitForTimeout(2200); const g = p.locator(PORTE(7)).first(); ok(await g.isVisible(), d + ' : pas de porte'); ok(!(await p.locator(PORTE(4)).first().isVisible()), d + ' : deux portes'); const t = await g.innerText(); ok(/Jouer/i.test(t) && !/\d\s*(à \d\s*)?ans(?![a-zé])/.test(t), d + ' : la porte dit « ' + t.replace(/\s+/g, ' ') + ' »');
      if (D) await p.screenshot({ path: path.join(D, d + '.png') }); await g.tap({ timeout: 5000 }).catch(() => g.click({ force: true })); await p.waitForURL(/joueurs\/\?jeu=/, { timeout: 5000 }).catch(() => { }); ok(p.url() === U + 'joueurs/?jeu=' + d, d + ' : la porte mène à ' + p.url());
    } catch (e) { ok(false, d + ' : ' + e.message.split('\n')[0]); } await c.close();
  } }));
  console.log(jeux.length - sans.length + ' jeux à portes ; sans portes : ' + sans.join(', '));
  for (const [w, h] of [[1024, 768], [390, 844], [844, 390]]) for (const [age, debut, serie] of [[5, 0, '4'], [5, 1.5, '7'], [7, -1.5, '4'], [7, 0, '7'], [9, 0, '7']]) {
    const c = await nav.newContext({ viewport: { width: w, height: h } }), p = await c.newPage(), t = w + ' ' + age + ' ans ' + debut + ' : '; await p.goto(U + 'joueurs/?jeu=jeu-metro'); ok(await p.isHidden('#debut'), t + 'le niveau de début attend l’âge'); await p.fill('#nom', 'Léo'); await p.click('#annees [data-age="' + age + '"]'); await p.click('#debuts [data-debut="' + debut + '"]');
    if (D && age === 5 && debut) { await p.waitForTimeout(2500); await p.screenshot({ path: path.join(D, 'creation-' + w + '.png'), fullPage: true }); }
    ok(await p.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1 && [...document.querySelectorAll('#debuts button')].every(b => b.scrollWidth <= b.clientWidth + 2 && b.offsetHeight >= 44)), t + 'boutons de départ coupés');
    await p.click('#valider'); await p.waitForURL(/jeu-metro/); const r = await p.evaluate(() => [document.documentElement.dataset.palier, Joueurs.difficulte()]); ok(r[0] === serie && Math.abs(r[1] - age - debut) < 0.01, t + 'série ' + r[0] + ', niveau ' + r[1]); await c.close();
  }
  { const c = await nav.newContext(), p = await c.newPage(); await p.goto(U + 'joueurs/?jeu=jeu-metro'); await p.click('#sans'); await p.waitForURL(/jeu-metro/); await p.goto(U + 'jeu-metro/?accueil=1'); await p.waitForTimeout(800); ok(await p.isVisible('#age4') && await p.isVisible('#age7'), 'sans joueur : les deux portes'); await c.close(); }
  await nav.close(); console.log(faux ? faux + ' erreur(s) sur ' + n : 'Tout est bon : ' + n + ' contrôles'); process.exit(faux ? 1 : 0);
})();
