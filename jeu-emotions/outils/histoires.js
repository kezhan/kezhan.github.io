/* Lit toutes les petites histoires, en essayant chaque choix, et vérifie que rien ne déborde, que rien n'est noté et que rien n'est compté.
 *   python3 -m http.server 8811 &   (racine du site)      node jeu-emotions/outils/histoires.js [LxH] [dossier de captures] */
const { chromium } = require('playwright');
const [w, h] = (process.argv[2] || '390x844').split('x').map(Number), dir = process.argv[3];
(async () => {
  const nav = await chromium.launch(), c = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: true }), p = await c.newPage(), S = [];
  p.on('pageerror', e => S.push('erreur : ' + e.message));
  await c.route(u => u.hostname !== 'localhost', r => r.abort());
  await p.goto('http://localhost:8811/joueurs/'); await p.waitForFunction(() => window.Joueurs);
  await p.evaluate(() => Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[1], age: '9' }).id));
  await p.goto('http://localhost:8811/jeu-emotions/'); let n = 0, lues = 0;
  const vu = async ou => {
    await p.waitForTimeout(400);
    (await p.evaluate(() => {
      const r = [], bas = innerHeight;
      document.querySelectorAll('#choix button, .recit, .c-perso, .c-objet, #texte, #barre button, #barre a').forEach(e => { const b = e.getBoundingClientRect(); if (!b.width) return; const n = e.id || e.className;
        if (b.left < -1 || b.right > innerWidth + 1 || b.bottom > bas + 1 || b.top < -1) r.push(n + ' sort de l’écran'); if (/^(BUTTON|A)$/.test(e.tagName) && (b.height < 43 || b.width < 43)) r.push(n + ' trop petit'); if (!/c-/.test(e.className) && e.scrollWidth > e.clientWidth + 1 && e.clientWidth) r.push(n + ' texte coupé'); });
      const v = document.querySelector('.vignette').getBoundingClientRect(); if (v.height < 110) r.push('image trop petite : ' + Math.round(v.height)); [...document.querySelectorAll('.c-perso svg, .c-perso img')].forEach(e => { const b = e.getBoundingClientRect(); if (b.top < v.top - 2 || b.width < 45) r.push('personnage mal placé'); });
      return r;
    })).forEach(x => S.push(ou + ' : ' + x));
    if (dir) await p.screenshot({ path: dir + '/h' + w + '-' + String(n++).padStart(3, '0') + '.png' });
  };
  const suite = async k => { await p.waitForTimeout(100); await p.locator('.suites button').nth(k || 0).click(); };
  for (const serie of [4, 7, 9]) {
    if (serie === 4) await p.locator('.age[data-age="7"]').evaluate(() => document.querySelector('.age[data-age="4"]').click());
    else { if (serie === 9) await p.evaluate(() => { const k = 'jeu-emotions', m = JSON.parse(localStorage.getItem(k) || '{}'); m.fait = m.fait || { 4: [], 7: [] }; m.fait[9] = ['nuances']; localStorage.setItem(k, JSON.stringify(m)); }), await p.reload(), await p.evaluate(() => document.querySelector('.age[data-age="7"]').click()); if (await p.evaluate(s => +document.body.dataset.serie !== s, serie)) await p.locator('#plusDifficile').click(); }
    if (await p.evaluate(() => +document.body.dataset.serie) !== serie) { S.push('série ' + serie + ' introuvable'); continue; }
    if (dir) { await p.waitForTimeout(500); await p.screenshot({ path: dir + '/h' + w + '-' + String(n++).padStart(3, '0') + '.png' }); }
    const avant = await p.evaluate(() => localStorage.getItem('jeu-emotions') + JSON.stringify(Joueurs.points ? Joueurs.points() : 0));
    const nb = await p.locator('.conte-choix').count(); if (nb !== 4) S.push('série ' + serie + ' : ' + nb + ' histoires');
    for (let i = 0; i < nb; i++) {
      const ou = serie + '/' + i; await p.waitForTimeout(480); await p.locator('.conte-choix').nth(i).click();
      while (await p.locator('.suites button').count()) { await vu(ou + ' début'); await suite(); }
      await vu(ou + ' ressent'); await p.waitForTimeout(100); await p.locator('.sentir .opt').nth(i).click(); await vu(ou + ' confie'); await suite();
      for (let k = 0; k < 3; k++) { await vu(ou + ' agir'); await p.locator('.gestes .opt').nth(k).click(); await vu(ou + ' choix ' + k); if (k < 2) await suite(1); }
      if (await p.locator('.suites button').count() !== 1) S.push(ou + ' : tout est essayé, il ne reste que « La suite »'); await suite(); await vu(ou + ' fin'); await suite(); await vu(ou + ' parler');
      if (await p.evaluate(() => !document.querySelector('#bravo').hidden)) S.push(ou + ' : une histoire ne se réussit pas'); await suite(1); lues++;
    }
    if (await p.locator('.lue').count() !== 4) S.push('histoires lues non marquées');
    if (avant !== await p.evaluate(() => localStorage.getItem('jeu-emotions') + JSON.stringify(Joueurs.points ? Joueurs.points() : 0))) S.push('série ' + serie + ' : une histoire a compté');
  }
  await nav.close(); console.log(w + 'x' + h + ' : ' + lues + ' histoires lues, ' + S.length + ' souci(s)'); [...new Set(S)].slice(0, 25).forEach(x => console.log('  ' + x)); process.exit(S.length ? 1 : 0);
})();
