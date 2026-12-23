/* Ce qui se mesure sans vraie tablette : ce que la carte graphique doit dessiner à chaque image (appels, triangles),
 * et le délai entre le doigt qui se lève et l'image suivante, processeur ralenti quatre fois.
 *
 *   node outils/mesure.js            # écrit un tableau
 *
 * Le rendu est ici logiciel : les images par seconde ne disent rien de la vitesse d'une tablette. */
const { ouvrir, accueil, pause } = require('./commun.js');

const tout = { muet: true, fait: { 4: {}, 7: {} } };
['terre', 'mer', 'froid', 'chaud', 'manchot', 'ours', 'lion', 'kangourou', 'france', 'nuit'].forEach(m => { tout.fait[4][m] = 1; });
['continents1', 'continents2', 'oceans', 'equateur', 'pays', 'capitales', 'fleuves', 'montagnes', 'journuit', 'saisons', 'voyage'].forEach(m => { tout.fait[7][m] = 1; });

(async () => {
  const { nav, page, cdp, doigts } = await ouvrir(1180, 820, { avant: 'try { if (!localStorage.getItem("jeu-3d-globe")) localStorage.setItem("jeu-3d-globe", ' + JSON.stringify(JSON.stringify(tout)) + '); } catch (e) {}' });
  await accueil(page, '?q=0');
  const info = () => page.evaluate(() => { const i = __globe.monde.rendu.info; return { appels: i.render.calls, triangles: i.render.triangles, geometries: i.memory.geometries, textures: i.memory.textures, programmes: i.programs.length }; });
  const lignes = [];
  const noter = async nom => { await pause(1500); const i = await info(); lignes.push([nom, i.appels, i.triangles, i.geometries, i.textures, i.programmes]); };
  let q = '?q=0';
  const mission = async (age, n) => {
    await accueil(page, q);                     // on repart de l'accueil : aucune fenêtre ne traîne
    await page.tap('.age[data-age="' + age + '"]'); await pause(600);
    await page.tap('#bPasseport'); await pause(300);
    await page.tap('#pPages li:nth-child(' + n + ') button'); await pause(1800);
  };
  await noter('accueil');
  await mission(4, 1); await noter('4 ans, mission 1 (animaux posés)');
  await mission(4, 9); await noter('4 ans, la France (contour)');
  await mission(7, 1); await noter('7 ans, mission 1');
  await mission(7, 7); await noter('7 ans, les fleuves (4 rubans)');
  await mission(7, 6); await pause(1500); await noter('7 ans, une question ouverte');
  console.log(['scène', 'appels', 'triangles', 'géométries', 'textures', 'programmes'].join(' | '));
  lignes.forEach(l => console.log(l.join(' | ')));

  // le délai toucher -> image suivante, processeur ralenti 4 fois ; image la plus légère (?q=2), celle d'une tablette lente
  if (process.env.GLOBE_DELAI === '0') { await nav.close(); return; }
  q = '?q=2'; await mission(4, 2); await pause(6000);
  await page.evaluate(() => {
    window.__delais = [];
    let t0 = 0;
    document.addEventListener('pointerup', e => { t0 = e.timeStamp; }, true);
    new MutationObserver(() => { if (!t0) return; const d = t0; t0 = 0; const t1 = performance.now(); requestAnimationFrame(t2 => { window.__delais.push([t1 - d, t2 - d]); }); })
      .observe(document.getElementById('touche'), { attributes: true, attributeFilter: ['class'] });
  });
  for (const taux of [1, 4]) {
    await cdp.send('Emulation.setCPUThrottlingRate', { rate: taux });
    await page.evaluate(() => { window.__delais.length = 0; });
    for (let i = 0; i < 12; i++) {
      await page.evaluate(() => { const e = window.__globe.etat(); if (e.bloque) document.getElementById('tSuite').click(); });
      // on touche le ciel près du bord du globe : la réponse est une onde, sans avancer dans la mission
      const p = await page.evaluate(() => { const v = __globe.monde.vue; return [v.cx + v.rayonPx * 0.3, v.cy + v.rayonPx * 0.3]; });
      const bon = await page.evaluate(([x, y]) => { const h = __globe.monde.viser(x, y); return __globe.monde.lieu(h.lat, h.lon) < 10; }, p);
      if (!bon) { await doigts.glisser(p[0], p[1], p[0] + 90, p[1], 5); await pause(1500); i--; continue; }   // on cherche une terre : une erreur, pas une réussite
      await doigts.toucher(p[0], p[1]); await pause(900);
    }
    const d = await page.evaluate(() => window.__delais);
    const med = k => { const s = d.map(x => x[k]).sort((a, b) => a - b); return s.length ? Math.round(s[Math.floor(s.length / 2)]) : NaN; };
    console.log('processeur ÷' + taux + ' : toucher -> réaction du jeu ' + med(0) + ' ms, -> image suivante ' + med(1) + ' ms (médianes de ' + d.length + ' touchers ; rendu logiciel)');
  }
  await nav.close();
})();
