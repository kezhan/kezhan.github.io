// node jeux/outils/personnage.js [http://localhost:8123/] [--voir=FOLDER] : on the home page the character comes in 3D, also when the browser announces « save data » (Chrome's Data Saver); at the next visit its picture is there at once; without WebGL a drawing stays
'use strict';
const { chromium } = require('playwright'), U = (process.argv[2] || '').startsWith('http') ? process.argv[2] : 'http://localhost:8123/', V = (process.argv.find(a => a.startsWith('--voir=')) || '').slice(7); let ko = 0;
const ok = (v, t) => { if (!v) ko++; console.log((v ? '✓ ' : '✗ ') + t); };
(async () => {
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader'] }), c = await b.newContext({ viewport: { width: 390, height: 844 } }), p = await c.newPage(); let err = '';
  p.on('pageerror', e => { err += e.message; }); await p.addInitScript(() => Object.defineProperty(navigator.connection || navigator, 'saveData', { get: () => true }));
  const premier = () => p.evaluate(() => document.querySelector('#perso').firstElementChild.tagName.toLowerCase()), aller = () => p.goto(U + 'jeux/', { waitUntil: 'domcontentloaded' }), en3d = () => p.waitForSelector('#perso canvas', { timeout: 30000 }).then(() => true, () => false);
  await p.goto(U + 'jeux/noel.html'); await p.goto(U + 'jeux/', { waitUntil: 'domcontentloaded' }); await p.evaluate(() => Joueurs.creer({ nom: 'Essai', perso: 'lapin', age: 8 }));
  await aller(); ok(await premier() === 'svg', 'première visite : le dessin d’abord'); ok(await en3d(), 'puis la 3D, même avec « économiser les données »');
  await p.route('**/scene.js', r => r.abort()); await aller(); ok(await premier() === 'img', 'visite suivante : l’image de la 3D, tout de suite'); if (V) await p.locator('#perso').screenshot({ path: V + '/personnage-image.png' });
  await p.unroute('**/scene.js'); await aller(); ok(await en3d(), 'et la 3D la remplace'); await p.waitForTimeout(1500); if (V) await p.locator('#perso').screenshot({ path: V + '/personnage-3d.png' });
  await p.evaluate(() => { const j = Joueurs.actif(); Joueurs.modifier(j.id, { perso: 'chat' }); }); await p.route('**/scene.js', r => r.abort()); await aller(); ok(await premier() === 'svg', 'le personnage a changé : l’ancienne image ne sert plus');
  await p.evaluate(() => Joueurs.supprimer(Joueurs.actif().id)); ok(await p.evaluate(() => localStorage.getItem('joueurs-corps') === null), 'joueur supprimé : son image aussi');
  const q = await (await b.newContext()).newPage(); await q.addInitScript(() => { const g = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t) { return /webgl/.test(t) ? null : g.apply(this, arguments); }; }); await q.goto(U + 'jeux/'); await q.waitForTimeout(2500); ok(await q.evaluate(() => !!document.querySelector('#perso svg')), 'sans 3D : le dessin reste');
  ok(!err, 'aucune erreur ' + err); await b.close(); console.log(ko ? ko + ' échec(s)' : 'Tout est juste.'); process.exit(ko ? 1 : 0);
})().catch(e => { console.log(e.message); process.exit(1); });
