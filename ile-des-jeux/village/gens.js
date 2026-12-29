/* The people of the village, each with a reason to be there (heroes of joueurs/heros3d.js). They come one after the other once the village is on the screen, and only move when they can be seen. */
import { heros } from '../../joueurs/heros3d.js';
const GENS = [      // name, place, where they look (degrees, 0 = south), gesture they make from time to time
  ['archimede', 24.2, -11.7, -90, 'Waving'],        // the baker, in front of the shop
  ['mei', 18.1, -11.9, 150, 'Interact'],            // keeps the market stall
  ['lina', -6.0, -30.9, 200, 'Cheering'],           // in the school yard, by the slide
  ['tom', -4.6, -22.6, -160, 'Waving']              // on his way to school
];
const cache = {};
export const boulanger = () => cache.b || (cache.b = heros('archimede'));
export async function peupler(monde, o) {
  const T = .72;
  for (const [nom, x, z, a, g] of o.peu ? GENS.slice(0, 1) : GENS) {
    await new Promise(r => (window.requestIdleCallback || (f => setTimeout(f, 400)))(r, { timeout: 2500 })); let h; try { h = await (nom === 'archimede' ? boulanger() : heros(nom)); } catch (e) { return; }
    const e0 = h.e0 = h.e0 || h.objet.scale.x, chez = () => { h.objet.position.set(x, 0, z); h.objet.rotation.y = a * Math.PI / 180; h.objet.scale.setScalar(e0 * T); monde.scene.add(h.objet); }; if (!h.objet.parent) chez(); h.corps.geometry.computeBoundingSphere();
    let suite = 3 + Math.random() * 5; monde.suivis.push((t, dt) => { if (h.objet.parent !== monde.scene) chez(); const d = Math.hypot(monde.pos.x - x, monde.pos.z - z), haut = monde.mode() !== 'rue'; h.objet.visible = !haut && d < 46; if (!h.objet.visible || o.calme) return; h.avance(dt); suite -= dt; if (d < 5 && suite > 1.5) suite = Math.min(suite, 1.5); if (suite < 0) { suite = 6 + Math.random() * 7; h.geste(g, 1); } });
  }
}
