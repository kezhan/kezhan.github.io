// La ville en 3D jouée par un robot : NODE jeu-gardiens/outils/ville3d.js [--captures DOSSIER] (site servi sur http://localhost:8123, ou --url)
// Le personnage va partout où l'on touche (autour des immeubles, par le pont), l'île tourne, la bulle ouvre la mission, la mission réussie change la ville,
// rien ne tourne pendant une mission, le bouton 2D/3D est retenu, et sans 3D le dessin plat reste.
'use strict';
const { chromium } = require('playwright'), fs = require('fs');
const arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', 'http://localhost:8123/jeu-gardiens/'), CAPT = arg('captures', ''), GL = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'];
let n = 0, faux = 0; const ok = (v, q) => { n++; if (!v) { faux++; console.log('  ! ' + q); } };
// la part des pixels qui changent nettement entre deux photos
const ecart = (p, a, b) => p.evaluate(async l => { const d = await Promise.all(l.map(async s => { const i = new Image(); i.src = 'data:image/png;base64,' + s; await i.decode(); const c = document.createElement('canvas'); c.width = i.width; c.height = i.height; const x = c.getContext('2d'); x.drawImage(i, 0, 0); return x.getImageData(0, 0, i.width, i.height).data; })); let n = 0; for (let i = 0; i < d[0].length; i += 4) if (Math.abs(d[0][i] - d[1][i]) + Math.abs(d[0][i + 1] - d[1][i + 1]) + Math.abs(d[0][i + 2] - d[1][i + 2]) > 60) n++; return n / (d[0].length / 4); }, [a.toString('base64'), b.toString('base64')]);
const vue = p => p.waitForFunction(() => window.Gardiens && Gardiens.vue3D() && Gardiens.vue3D().pourEssai.mesure.images > 5, null, { timeout: 40000 });
(async () => {
  const nav = await chromium.launch({ args: GL }); if (CAPT) fs.mkdirSync(CAPT, { recursive: true });
  for (const [w, h] of [[1024, 768], [390, 844], [844, 390]]) {
    const p = await nav.newPage({ viewport: { width: w, height: h }, hasTouch: true }), ou = w + 'x' + h, photo = q => CAPT ? p.screenshot({ path: CAPT + '/' + ou + '-' + q + '.png' }) : 0;
    // ce que l'enfant voit vraiment : le panneau a les mêmes pixels avec et sans la 3D derrière lui (un clic, lui, traverserait la 3D sans rien dire)
    const devant = async q => { const el = p.locator(q).first(), b = await el.boundingBox(), clip = { x: b.x + b.width * 0.3, y: b.y + b.height * 0.3, width: b.width * 0.4, height: b.height * 0.4 }; const a = await p.screenshot({ clip }); await p.evaluate(() => { document.querySelector('#ville3d').style.visibility = 'hidden'; }); const c = await p.screenshot({ clip }); await p.evaluate(() => { document.querySelector('#ville3d').style.visibility = ''; }); const e1 = await ecart(p, a, c); ok(e1 < 0.05, ou + ' : la 3D cache ' + q + ' (' + (100 * e1).toFixed(1) + ' % des pixels changent)');
      await el.evaluate(e => { e.style.visibility = 'hidden'; }); const d = await p.screenshot({ clip }); await el.evaluate(e => { e.style.visibility = ''; }); ok(await ecart(p, a, d) > 0.2, ou + ' : ' + q + ' n’est pas dessiné à l’écran'); };
    p.on('pageerror', e => ok(false, ou + ' erreur JS : ' + e.message)); p.on('console', m => { if (m.type() === 'error') ok(false, ou + ' console : ' + m.text()); });
    await p.goto(URL0); await p.evaluate(() => localStorage.setItem('gardiens-planete', JSON.stringify({ muet: true, fait: { 4: { tri1: 3, fleurs: 3 } } }))); await p.reload(); await p.waitForSelector('html.pret'); await vue(p); await p.waitForTimeout(3000); await photo('accueil');
    await devant('.enseigne'); await p.click('.age[data-age="4"]', { force: true }); await p.waitForTimeout(3500); await devant('#jauge'); await devant('.mission.faite'); await photo('carte');
    // le vrai doigt : on touche un point du sol visible à l'écran
    const pos = () => p.evaluate(() => Gardiens.vue3D().pourEssai.heros()), arrive = async (x, z, t) => { const d = Date.now(); for (;;) { const e = await p.evaluate(() => ({ h: Gardiens.vue3D().pourEssai.heros(), m: Gardiens.vue3D().pourEssai.marche() })); if (!e.m) return Math.hypot(e.h[0] - x, e.h[2] - z); if (Date.now() - d > t) return 99; await p.waitForTimeout(150); } };
    const a0 = await pos(), pt = await p.evaluate(() => Gardiens.vue3D().pourEssai.ecran(3.6, 6.2)); const libre = await p.evaluate(q => { const e = document.elementFromPoint(q.x, q.y); return !!e && e.id === 'carte'; }, pt); ok(libre, ou + ' : le sol devant le personnage n’est pas touchable');
    await p.touchscreen.tap(pt.x, pt.y); await p.waitForTimeout(300); const l = await arrive(3.6, 6.2, 25000); ok(l < 1.2, ou + ' : le personnage ne va pas où l’on touche (écart ' + l.toFixed(2) + ', parti de ' + a0.map(v => v.toFixed(1)) + ')');
    if (w === 1024) for (const [d, a, q] of [[[-1.5, 4.9], [-1.5, -5.6], 'derrière les immeubles'], [[2, 6], [9, 2], 'de l’autre côté de la rivière'], [[9, 2], [-8.5, 1], 'retour par le pont'], [[-8.5, 1], [-6, 9.0], 'le tour de la mare'], [[0, 6], [-1, 1], 'au milieu des immeubles'], [[0, 6], [20, 3], 'dans le vide'], [[2, 6], [6.6, 3], 'dans la rivière'], [[4, 5], [6.7, 0], 'sur le pont']]) {
      const f = await p.evaluate(o => { const e = Gardiens.vue3D().pourEssai; e.depart(o.d[0], o.d[1]); e.aller(o.a[0], o.a[1]); return 1; }, { d, a }); let secoue = 0, der = null;
      const fin = await (async () => { const t0 = Date.now(); while (Date.now() - t0 < 60000) { const e = await p.evaluate(() => ({ h: Gardiens.vue3D().pourEssai.heros(), m: Gardiens.vue3D().pourEssai.marche() })); if (der && e.m && Math.hypot(e.h[0] - der[0], e.h[2] - der[2]) < 0.01) secoue++; der = e.h; if (!e.m) return e.h; await p.waitForTimeout(400); } return null; })();
      const touche = Math.hypot(a[0], a[1]) < 10 && !/milieu|rivière$/.test(q) || q === 'de l’autre côté de la rivière'; ok(fin && f && (!touche || Math.hypot(fin[0] - a[0], fin[2] - a[1]) < 0.6) && secoue < 4, ou + ' : ' + q + ', arrivé en ' + (fin ? fin.map(v => v.toFixed(1)) : 'jamais') + ', sur place ' + secoue + ' fois');
    }
    // tourner l'île
    const c = await p.evaluate(() => { const r = document.querySelector('#carte').getBoundingClientRect(), m = document.querySelector('#missions').getBoundingClientRect(); return { x: r.width / 2, y: m.top - 60 }; }), an = () => p.evaluate(() => Gardiens.vue3D().pourEssai.angle());
    const a1 = await an(); await p.mouse.move(c.x - 60, c.y); await p.mouse.down(); await p.mouse.move(c.x + 80, c.y, { steps: 6 }); await p.mouse.up(); ok(Math.abs(await an() - a1) > 0.5, ou + ' : l’île ne tourne pas'); ok(!(await p.evaluate(() => Gardiens.vue3D().pourEssai.marche())), ou + ' : tourner fait marcher'); await p.waitForTimeout(1200); await photo('tournee');
    await p.mouse.move(c.x + 80, c.y); await p.mouse.down(); await p.mouse.move(c.x - 60, c.y, { steps: 6 }); await p.mouse.up(); await p.waitForTimeout(2500);
    // la bulle est à l'écran et ouvre la mission
    const b = await p.evaluate(() => Gardiens.vue3D().pourEssai.bulle()), sur = await p.evaluate(q => { const e = document.elementFromPoint(q.x, q.y); return e && (e.id || e.className); }, b); ok(sur === 'carte', ou + ' : la bulle est cachée par ' + sur + ' (' + Math.round(b.x) + ', ' + Math.round(b.y) + ')');
    await p.touchscreen.tap(b.x, b.y); await p.waitForTimeout(700); ok(await p.evaluate(() => document.body.dataset.ecran === 'jeu'), ou + ' : la bulle n’ouvre pas la mission');
    if (await p.evaluate(() => document.body.dataset.ecran === 'jeu')) {
      const i1 = await p.evaluate(() => Gardiens.vue3D().pourEssai.mesure.images); await p.waitForTimeout(700); ok(await p.evaluate(() => Gardiens.vue3D().pourEssai.mesure.images) === i1, ou + ' : la 3D tourne pendant la mission');
      for (let k = 0; k < 12; k++) { const x = p.locator('.cible.marche:not([data-type="garde"]) .zone'); if (!await x.count()) break; await x.first().dispatchEvent('click'); await p.waitForTimeout(120); }
      await p.waitForSelector('#fin:not([hidden])', { timeout: 9000 }); await p.waitForTimeout(2500); await devant('.fin-carte h2'); await p.click('#fin-suite', { force: true }); await p.waitForTimeout(2600); await photo('change'); await p.waitForTimeout(6000); await photo('apres');
    }
    await p.click('#btn-vue', { force: true }); await p.waitForTimeout(300); ok(await p.evaluate(() => getComputedStyle(document.querySelector('#ville')).display !== 'none' && getComputedStyle(document.querySelector('#ville3d')).display === 'none' && JSON.parse(localStorage.getItem('gardiens-planete')).plat === true), ou + ' : le dessin plat ne revient pas'); await photo('plat');
    await p.reload(); await p.waitForSelector('html.pret'); await p.waitForTimeout(800); ok(!(await p.evaluate(() => Gardiens.vue3D())), ou + ' : le choix 2D est oublié'); await p.click('.age[data-age="4"]', { force: true }); await p.waitForTimeout(400); await p.click('#btn-vue', { force: true }); await vue(p);
    await p.evaluate(() => document.querySelector('#ville3d').dispatchEvent(new Event('webglcontextlost', { cancelable: true }))); await p.waitForTimeout(400); ok(await p.evaluate(() => !Gardiens.vue3D() && !document.body.classList.contains('en3d') && document.querySelector('#btn-vue').hidden), ou + ' : 3D perdue, le dessin plat ne reprend pas');
    await p.close(); console.log('— ' + ou);
  }
  const p = await nav.newPage(); await p.addInitScript(() => { const g = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t) { return /webgl/.test(t) ? null : g.apply(this, arguments); }; }); await p.goto(URL0); await p.waitForSelector('html.pret'); await p.click('.age[data-age="7"]', { force: true }); await p.waitForTimeout(600);
  ok(await p.evaluate(() => document.querySelector('#btn-vue').hidden && !document.body.classList.contains('en3d') && document.querySelectorAll('.mission').length === 6), 'sans WebGL : le jeu ne marche pas en dessin plat'); await nav.close();
  console.log(faux ? faux + ' erreur(s) sur ' + n : 'Tout est bon : ' + n + ' contrôles'); process.exit(faux ? 1 : 0);
})().catch(e => { console.log('ARRÊT ' + e.message); process.exit(1); });
