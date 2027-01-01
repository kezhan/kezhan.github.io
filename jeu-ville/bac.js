/* The ferry of a city cut in two by a wide river with no bridge (Shanghai: the Huangpu between the Bund and Pudong).
 * The builder (outils/fabriquer.py, key "bacs" of villes.json) lays a deck from quay to quay, named 'bac' among the bridges: for the ground it is a bridge, so the ways, the robots and
 * the people need no other rule. Here the deck becomes a boat: it is always level with the walker, and once aboard it carries them across.
 *   const b = bac(o) ; o = { dire(text, ms), son(name) }
 *   b.ouvrir(ville, texts) after a city is loaded (texts: { monte, arrive } from villes/ID.js, key bac) ; b.sur(x, z) is this the lane (nobody of the crowd stands there) ;
 *   b.temps(pos, dt) every frame, moves pos when the boat carries ; b.etat() for the robots. */
import { THREE } from '../joueurs/promenade3d.js';
const { hypot, min, max, atan2, abs } = Math, LONG = 24, LARGE = 8.4, VITESSE = 15;
function bateau() {      // drawn by us: a small river ferry, white and blue, a cabin, a funnel
  const g = new THREE.Group(), mat = c => new THREE.MeshLambertMaterial({ color: c }), f = new THREE.Shape(), a = LONG / 2, b = LARGE / 2;
  f.moveTo(-a, -b * .7); f.lineTo(-a + 2.5, -b); f.lineTo(a - 2.5, -b); f.lineTo(a, -b * .7); f.lineTo(a, b * .7); f.lineTo(a - 2.5, b); f.lineTo(-a + 2.5, b); f.lineTo(-a, b * .7); f.closePath();
  const coque = new THREE.Mesh(new THREE.ExtrudeGeometry(f, { depth: 1.9, bevelEnabled: false }), mat('#27507a')); coque.rotation.x = Math.PI / 2; coque.position.y = -.12; g.add(coque);      // from the deck down into the water
  const pont = new THREE.Mesh(new THREE.ShapeGeometry(f), mat('#d9c9a6')); pont.rotation.x = -Math.PI / 2; pont.position.y = -.1; g.add(pont);
  for (const k of [-1, 1]) {      // along each side: a white rail, a cabin with a long window, lifebuoys
    const lisse = new THREE.Mesh(new THREE.BoxGeometry(LONG - 6, .12, .12), mat('#ffffff')); lisse.position.set(0, .95, k * (b - .15)); g.add(lisse);
    for (let x = -a + 3; x <= a - 3; x += 3) { const p = new THREE.Mesh(new THREE.BoxGeometry(.1, 1, .1), mat('#ffffff')); p.position.set(x, .45, k * (b - .15)); g.add(p); }
    const cabine = new THREE.Mesh(new THREE.BoxGeometry(7, 2.5, 1.1), mat('#f4f1ea')); cabine.position.set(-1, 1.15, k * (b - .85)); g.add(cabine);
    const vitre = new THREE.Mesh(new THREE.BoxGeometry(6, .9, .06), mat('#6fa8c9')); vitre.position.set(-1, 1.55, k * (b - .28)); g.add(vitre);
    for (const x of [-7.5, 5.5]) { const r = new THREE.Mesh(new THREE.TorusGeometry(.32, .11, 6, 12), mat('#e2543b')); r.position.set(x, .6, k * (b - .08)); g.add(r); }
  }
  const toit = new THREE.Mesh(new THREE.BoxGeometry(8, .2, LARGE - .5), mat('#ffffff')); toit.position.set(-1, 2.5, 0); g.add(toit);
  const chem = new THREE.Mesh(new THREE.CylinderGeometry(.5, .6, 1.8, 10), mat('#e2543b')); chem.position.set(-2.5, 3.45, 0); g.add(chem);
  const bande = new THREE.Mesh(new THREE.CylinderGeometry(.52, .52, .35, 10), mat('#1d2340')); bande.position.set(-2.5, 4.2, 0); g.add(bande);
  g.traverse(m => { if (m.isMesh) m.castShadow = true; }); return g;
}
export function bac(o) {
  let L = [], ville = null, T = {}, dit = 0;      // the lanes of the city: { p (the deck), s0, s1 (where the river begins and ends along it), g (the boat), s (where the boat is), sens (which way it carries, 0 when nobody is aboard) }
  const dans = (l, x, z) => { let r = false; for (let i = 0, j = l.length - 1; i < l.length; j = i++) if (l[i][1] > z !== l[j][1] > z && x < (l[j][0] - l[i][0]) * (z - l[i][1]) / (l[j][1] - l[i][1]) + l[i][0]) r = !r; return r; };
  const le = (q, x, z) => (x - q.p.a[0]) * q.p.u[0] + (z - q.p.a[1]) * q.p.u[1];
  function poser(q) { const p = q.p, x = p.a[0] + p.u[0] * q.s, z = p.a[1] + p.u[1] * q.s; q.g.position.set(x, ville.S.tablier(p, x, z) + .04, z); }
  return {
    ouvrir(v, textes) {
      L = []; ville = v; T = textes || {}; dit = 0; const eau = (x, z) => (v.v.berges || []).some(l => dans(l, x, z));
      for (const p of v.v.ponts) { if (p.n !== 'bac') continue; let s0 = null, s1 = 0; for (let s = 0; s <= p.l; s += .5) if (eau(p.a[0] + p.u[0] * s, p.a[1] + p.u[1] * s)) { if (s0 === null) s0 = s; s1 = s; } if (s0 === null) continue;
        const q = { p, s0: s0 + LONG / 2 - 1, s1: s1 - LONG / 2 + 1, g: bateau(), s: 0, sens: 0 }; q.g.rotation.y = atan2(-p.u[1], p.u[0]); q.s = q.s0; poser(q); v.scene.add(q.g); L.push(q); }
    },
    sur: (x, z) => L.some(q => dans(q.p.p, x, z)),
    temps(pos, dt) {
      for (const q of L) {
        const s = le(q, pos.x, pos.z), a = abs((pos.x - q.p.a[0]) * q.p.u[1] - (pos.z - q.p.a[1]) * q.p.u[0]), dessus = a < LARGE / 2 + .6 && s > q.s0 - LONG / 2 - 1 && s < q.s1 + LONG / 2 + 1 && abs(pos.y - ville.S.tablier(q.p, pos.x, pos.z)) < 1.6;
        if (!dessus) { q.sens = 0; q.s += max(-VITESSE * 2 * dt, min(VITESSE * 2 * dt, max(q.s0, min(q.s1, s)) - q.s)); poser(q); continue; }      // nobody aboard: the boat waits on the walker's side
        if (!q.sens) { q.sens = s < (q.s0 + q.s1) / 2 ? 1 : -1; q.s = max(q.s0, min(q.s1, s)); if (T.monte && dit !== q.sens) { dit = q.sens; o.dire(T.monte, 7000); o.son('moteur'); } }
        const but = q.sens > 0 ? q.s1 : q.s0, reste = (but - q.s) * q.sens;
        if (reste > .05) { const d = min(reste, VITESSE * dt * min(1, .25 + reste / 12)); q.s += d * q.sens; pos.x += q.p.u[0] * d * q.sens; pos.z += q.p.u[1] * d * q.sens; if (reste - d <= .05 && T.arrive) o.dire(T.arrive, 6000); }      // the boat and its passenger move together ; it slows down near the quay
        const s2 = max(q.s > q.s0 + .1 ? q.s - LONG / 2 + 1.3 : -1e9, min(q.s < q.s1 - .1 ? q.s + LONG / 2 - 1.3 : 1e9, le(q, pos.x, pos.z))), e = s2 - le(q, pos.x, pos.z); if (e) { pos.x += q.p.u[0] * e; pos.z += q.p.u[1] * e; }      // on the river nobody steps off the ends of the boat ; at a quay, the end that touches it is open
        poser(q);
      }
    },
    etat: () => L.map(q => ({ s: q.s, s0: q.s0, s1: q.s1, sens: q.sens, a: q.p.a, u: q.p.u, x: q.g.position.x, y: q.g.position.y, z: q.g.position.z }))
  };
}
