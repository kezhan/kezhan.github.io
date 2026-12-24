// Fabrique apercu.jpg (640x360) : une vraie capture du jeu, sans les boutons.   node outils/apercu.mjs
import { page, base, fin } from './navigateur.mjs';
import { fileURLToPath } from 'url';
const p = await page(1280, 720); await p.goto(base + '?beau&tout&age=4&m=8'); await p.waitForFunction('window.__jeu && __jeu.etat().ecran === "jeu"', null, {timeout: 60000});
await p.evaluate(() => {
  const {M, J} = __jeu; J.figer(true); const g = J.prendre('grue'); g.versXZ(1.5, 0.5); g.y = 11; const t = new M.T.Group(); t.add(M.fusion([M.pose('toit', 0, 0, 0), M.pose('toit', 0, 0, 0, Math.PI)])); J.ajoute(t); g.prendre(t, 3.7, 2.6, 1.9);
  M.mFantome.visible = false; M.ecole.charpente.visible = true; M.scene.traverse(o => { if (o.isMesh && o.visible) { const b = new M.T.Box3().setFromObject(o), c = b.getCenter(new M.T.Vector3()), d = b.getSize(new M.T.Vector3()); if (c.x > 7.5 && c.x < 12.5 && Math.abs(c.z) < 2.5 && d.x < 14 && d.z < 14 && d.x > 3) o.visible = false; } }); J.prendre('pelleteuse').placer(-10.6, 6.6, -0.35); J.prendre('camion').placer(9.6, 5.2, Math.PI + 0.5); J.prendre('ouvriere').placer(-4.2, 7.8, -1.1, 'salue'); J.prendre('ouvrier').placer(3.6, 8, -1.9, 'joie');
  document.querySelectorAll('body > *').forEach(e => { if (e.id !== 'toile' && !e.contains(document.getElementById('toile'))) e.style.display = 'none'; });
  Object.assign(M.cam.marges, {h: 0, b: 0, d: 0, g: 0}); M.cadrer({x: 0.2, y: 4.4, z: 2, l: 30, h: 14.5, az: 14, el: 15}, true); for (let i = 0; i < 120; i++) M.maj(1 / 30); M.rendre();
}); await p.waitForTimeout(2500);
const u = await p.screenshot({timeout: 60000}); const q = await page(640, 360); await q.setContent(`<meta name="viewport" content="width=640"><body style="margin:0"><img style="width:640px;height:360px;display:block" src="data:image/png;base64,${u.toString('base64')}">`); await q.waitForTimeout(300);
await q.screenshot({path: fileURLToPath(new URL('../apercu.jpg', import.meta.url)), type: 'jpeg', quality: 88}); await fin();
