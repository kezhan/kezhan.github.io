// La fluidité, processeur ralenti 4 fois : appels de dessin, triangles, temps de calcul d'une image, délai du doigt.
//   node outils/mesurer.js      RACINE=autre/version node outils/mesurer.js
const { serveur, navigateur, page, pret, ou, racine } = require('./commun.js'), fs = require('fs'), path = require('path');
const espion = `(() => { const M = window.__m = { img: [], doigt: [] };
  const raf = window.requestAnimationFrame.bind(window); window.requestAnimationFrame = f => raf(t => { const a = performance.now(); f(t); M.img.push(performance.now() - a); });
  const add = EventTarget.prototype.addEventListener; EventTarget.prototype.addEventListener = function (n, f, o) { return add.call(this, n, /^pointer(down|up)$/.test(n) ? e => { const a = performance.now(); f(e); M.doigt.push(performance.now() - a); } : f, o); }; })()`;
const med = (a, q = .5) => a.length ? [...a].sort((x, y) => x - y)[Math.floor((a.length - 1) * q)] : 0;
(async () => {
  const s = await serveur(), nav = await navigateur();
  for (const f of ['corps', 'bras', 'objets']) console.log(f + '.glb', Math.round(fs.statSync(path.join(racine, 'jeu-3d-corps/modeles', f + '.glb')).size / 1024) + ' Ko');
  for (const [age, m, faux] of [[4, 1, 'poumons'], [4, 5, 'cotes'], [7, 2, 'coeur'], [7, 7, 'yeux'], [7, 6, 'triceps'], [7, 8, null]]) {
    const p = await page(nav, 1180, 820, [], { avant: espion }); await p.goto(s.base + `?age=${age}&m=${m}&q=0`); await pret(p);
    await p.waitForFunction(() => window.__jeu.etat.attendu); await p.waitForTimeout(1500);
    const c = await p.context().newCDPSession(p); await c.send('Emulation.setCPUThrottlingRate', { rate: 4 });
    const q = faux && await ou(p, faux);
    await p.evaluate(() => { window.__m.img.length = window.__m.doigt.length = 0; }); await p.waitForTimeout(2500);
    const img = (await p.evaluate(() => window.__m.img)).filter(x => x > .3);
    if (q) for (let i = 0; i < 6; i++) { await p.touchscreen.tap(q.x, q.y); await p.waitForTimeout(120); }
    const d = (await p.evaluate(() => window.__m.doigt)).filter((x, i) => i % 2), r = await p.evaluate(() => window.__jeu.mesure());
    console.log(`${age} ans m${m} : ${r.appels} appels, ${Math.round(r.triangles / 1000)} k triangles, image ${med(img).toFixed(1)} ms, doigt ${q ? med(d).toFixed(1) + ' ms (pire ' + med(d, 1).toFixed(1) + ')' : '—'}`);
    await p.context().close();
  }
  await nav.close(); s.ferme();
})();
