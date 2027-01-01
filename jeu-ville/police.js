/* After an accident, the police come: blue light, two-tone horn (only twice), the car stops across the street, an officer gets out and puts a triangle down. No blame, no fright: first one looks after people, then one writes down what happened.
 * police({ scene(), S(), voiture(), enfant, autos(), Son, calme, poser }) → { arrive(x, z, cap, f): f() once the officer is there ; part() ; temps(dt) ; etat: '' 'route' 'la' 'repart' } */
import { THREE } from '../joueurs/promenade3d.js';
const { sin, cos, min, max, hypot, atan2, PI, floor } = Math;
export function police(o) {
  let etat = '', car = null, agent = null, triangle = null, feux = null, d = 0, D = 0, v = 0, t = 0, fin = null, B = null, f = [0, 1];
  function creer() {
    car = o.voiture(); const r = (x, c) => { const m = new THREE.Mesh(new THREE.BoxGeometry(.42, .17, .3), new THREE.MeshBasicMaterial({ color: c })); m.position.set(x, 1.56, -.3); car.add(m); return m; }; feux = [r(-.28, '#2f6bff'), r(.28, '#2f6bff')];
    agent = o.enfant({ peau: 3, poil: 0, coupe: 'court', haut: ['pull', '#26407e'], bas: ['pantalon', '#1f2a4a'], pieds: ['baskets', '#20242e'], tete: ['casquette', '#26407e'], dos: null }, 1.72);
    triangle = new THREE.Group(); const s = new THREE.Mesh(new THREE.TorusGeometry(.34, .05, 6, 3), new THREE.MeshBasicMaterial({ color: '#e2322b' })); s.rotation.z = PI / 2; s.position.y = .3; triangle.add(s);
  }
  // the longest straight piece of street that leads to the place ; from behind first
  function chemin(x, z, cap) { const S = o.S(), y = S.haut(x, z); let m = null; for (let i = 0; i < 24; i++) { const a = cap + PI + (i % 2 ? 1 : -1) * floor((i + 1) / 2) * PI / 12, s = [sin(a), cos(a)]; let L = 0; while (L < 46 && S.case_(x + s[0] * (L + 2), z + s[1] * (L + 2)) === 2 && Math.abs(S.haut(x + s[0] * (L + 2), z + s[1] * (L + 2), y) - y) < 5) L += 1; const n = L - i * .6; if (!m || n > m.n) m = { n, L, s }; } return m; }
  function ote() { if (!car) return; [car, agent.objet, triangle].forEach(q => q.removeFromParent()); etat = ''; fin = null; }
  return {
    arrive(x, z, cap, f0) { if (!car) creer(); ote(); const c = chemin(x, z, cap); B = [x, z]; f = c.s; D = max(6.2, min(c.L, 46)); d = D; v = 12; t = 0; fin = f0; etat = 'route'; o.scene().add(car); car.visible = true; car.loin(0); o.Son.bruit('klaxon'); },
    part() { if (etat === 'la' || etat === 'route') { etat = 'repart'; agent.objet.removeFromParent(); triangle.removeFromParent(); v = 0; fin = null; } }, ote, get etat() { return etat; }, get ou() { return agent && agent.objet.position; },
    temps(dt) {
      if (!etat) return; const S = o.S(); t += dt; const k = o.calme || floor(t * 5) % 2; feux[0].material.color.set(k ? '#4f8bff' : '#14245a'); feux[1].material.color.set(!o.calme && k ? '#14245a' : '#4f8bff');
      if (etat === 'route') { const avant = d; v = d - 6 < 16 ? max(1.2, (d - 6) * .85) : 13; d = max(6, d - v * dt); if (t > 1.1 && t - dt <= 1.1) o.Son.bruit('klaxon'); car.roues.forEach(r => { r.rotation.x += (avant - d) / .36; });
        if (d <= 6.05 || t > 9) { etat = 'la'; t = 0; const c = atan2(-f[0], -f[1]), q = [[1, .6], [-1, .6], [1, -1], [-1, -1]].map(([a, b]) => [B[0] + f[0] * (2.6 + b) + cos(c) * 1.9 * a, B[1] + f[1] * (2.6 + b) - sin(c) * 1.9 * a]).find(p => S.case_(p[0], p[1]) !== 0 && S.case_(p[0], p[1]) !== 4) || [B[0] + f[0] * 3, B[1] + f[1] * 3]; agent.objet.position.set(q[0], S.haut(q[0], q[1]), q[1]); agent.objet.rotation.y = atan2(B[0] - q[0], B[1] - q[1]); triangle.position.set(B[0] + f[0] * 4.2, S.haut(B[0] + f[0] * 4.2, B[1] + f[1] * 4.2) + .02, B[1] + f[1] * 4.2); triangle.rotation.y = c; o.scene().add(agent.objet, triangle); agent.va(0); } }
      if (etat === 'repart') { v = min(11, v + 5 * dt); d += v * dt; car.roues.forEach(r => { r.rotation.x -= v * dt / .36; }); if (d > D || t > 60) return ote(); }
      const x = B[0] + f[0] * d, z = B[1] + f[1] * d; o.poser(car, x, S.haut(x, z), z, atan2(-f[0], -f[1]) + (etat === 'repart' ? PI : 0) + (etat === 'route' ? 0 : etat === 'la' ? .5 : 0)); for (const a of o.autos()) if (hypot(a.x - x, a.z - z) < 9) a.v = 0;
      if (etat === 'la') { agent.temps(dt); if (t > .9 && fin) { const g = fin; fin = null; g(); } if (t > 90) { etat = 'repart'; agent.objet.removeFromParent(); triangle.removeFromParent(); v = 0; } }
    } };
}
