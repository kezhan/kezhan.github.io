// Toutes les questions du grand tour, l'une après l'autre, à cinq tailles : avec l'explication, rien ne sort du carnet, rien ne défile, aucune cible trop petite.
//   node jeu-tour-du-monde/outils/balayer.js [844x390 [3,17 dossier]]   une taille seulement ; ou les images de ces questions-là
'use strict';
const T = require('../../outils-jeux/tous.js'), TAILLES = [[390, 844], [844, 390], [360, 640], [1024, 768], [820, 1180]];
(async () => {
  const s = await T.serveur(), nav = await require('playwright').chromium.launch(); let faits = 0, soucis = 0;
  await Promise.all(TAILLES.filter(t => !process.argv[2] || process.argv[2] === t.join('x')).map(async t => {
    const c = await nav.newContext({ viewport: { width: t[0], height: t[1] }, reducedMotion: 'reduce', hasTouch: true, isMobile: true }), p = await c.newPage(), dire = m => { soucis++; console.log('  ✗ ' + t.join('x') + ' ' + m); };
    p.on('pageerror', e => dire(e.message));
    const base = `http://127.0.0.1:${s.address().port}`; await c.route(u => u.origin !== base, r => /fonts\.googleapis/.test(r.request().url()) ? r.fulfill({ contentType: 'text/css', body: `@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(${base}/jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}` }) : r.abort());
    await p.addInitScript(() => { if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: '9', tenue: {} }] })); });
    await p.goto(`http://127.0.0.1:${s.address().port}/jeu-tour-du-monde/`); await p.waitForFunction(() => window.__jeu); await p.evaluate(() => document.fonts.ready); await p.click('.choix-age[data-age="7"]'); await p.click('#btn-partir'); await p.waitForTimeout(600);
    if (await p.evaluate(() => document.body.dataset.serie) !== '9') { dire('le grand tour ne s’est pas ouvert'); return c.close(); }
    if (process.argv[3]) { await p.evaluate(() => window.__jeu.toutes()); for (const i of process.argv[3].split(',')) { await p.evaluate(i => { window.__jeu.poser(i); window.__jeu.finir(); }, +i); await p.waitForTimeout(500); await p.screenshot({ path: process.argv[4] + '/' + t.join('x') + '-' + i + '.png' }); } return c.close(); }
    const n = await p.evaluate(() => window.__jeu.toutes());
    for (let i = 0; i < n; i++) for (const etape of ['poser', 'indicer', 'finir']) {
      const r = await p.evaluate(async ([i, e]) => {
        window.__jeu[e](i); await new Promise(f => requestAnimationFrame(() => requestAnimationFrame(f)));
        const c = document.querySelector('#carnet'), b = c.getBoundingClientRect(), r = [], q = window.__jeu.etat.q;
        if (c.scrollHeight > c.clientHeight + 2) r.push('défile de ' + (c.scrollHeight - c.clientHeight));
        if (b.top < 40 || b.bottom > innerHeight + 1) r.push('carnet hors écran');
        for (const x of document.querySelectorAll('#reponses button, #btn-aide, #btn-dire, #consigne, #figure td, #figure th, #indices span')) { const z = x.getBoundingClientRect(); if (!z.width) continue; if (z.left < b.left || z.right > b.right || x.scrollWidth > x.clientWidth + 2 && x.tagName !== 'SPAN') r.push('déborde : ' + x.textContent.slice(0, 20)); if (x.tagName === 'BUTTON' && z.height < 43.5) r.push('petit : ' + x.textContent.slice(0, 20)); }
        const g = document.querySelector('#globe-zone').getBoundingClientRect(); if (Math.min(g.width, g.height) < (q.choix ? 0 : 150)) r.push('globe ' + Math.round(g.width) + 'x' + Math.round(g.height)); return [i + ' ' + q.s.id + ' ' + (q.x.id || 'énigme'), r];
      }, [i, etape]); faits++; if (r[1].length) dire(r[0] + ' ' + etape + ' : ' + r[1].join(' ; '));
    }
    await c.close();
  }));
  await nav.close(); s.close(); console.log(faits + ' écrans, ' + (soucis ? soucis + ' souci(s)' : 'tout tient.')); process.exit(soucis ? 1 : 0);
})();
