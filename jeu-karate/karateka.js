/* Le karatéka : un corps articulé (coudes, genoux, chevilles, poings) en karategi, avec la tête du personnage du joueur. Il suit les poses de gestes.js : on donne les mains et les pieds, les coudes et les genoux se trouvent seuls. */
import { creer, THREE } from '../joueurs/perso3d.js';
const V = (x, y, z) => new THREE.Vector3(x, y, z), HAUT = V(0, 1, 0), BRAS = 0.275, AVANT = 0.275, CUISSE = 0.425, JAMBE = 0.415, CHEVILLE = 0.065;
export const EPAULE = [0.185, 0.44], POIL = { chat: '#8f96a6', lapin: '#f1e9e2', renard: '#e8772e', ours: '#9a6a42', panda: '#2b2c3a', lion: '#f2b544', grenouille: '#66b949', hibou: '#a57a50' };
const lisse = o => new THREE.MeshStandardMaterial(Object.assign({ roughness: 0.8 }, o));
function tige(r1, r2, l, m) { const g = new THREE.Group(), c = new THREE.Mesh(new THREE.CylinderGeometry(r1, r2, l, 20, 1), m), a = new THREE.Mesh(new THREE.SphereGeometry(r1, 20, 14), m), b = new THREE.Mesh(new THREE.SphereGeometry(r2, 20, 14), m); c.position.y = l / 2; a.position.y = l; g.add(c, a, b); return g; }      // du point 0 (r2) vers +y (r1)
const _x = V(), _q = new THREE.Quaternion(), _m = new THREE.Matrix4();
function entre(o, a, b) { o.position.copy(a); _x.copy(b).sub(a).normalize(); o.quaternion.setFromUnitVectors(HAUT, _x); }
// deux os : le coude (ou le genou) est sur le cercle possible, du côté demandé
function pli(a, b, l1, l2, vers) {
  const d = b.clone().sub(a), n = Math.min(d.length(), (l1 + l2) * 0.9995); d.normalize(); const k = (l1 * l1 - l2 * l2 + n * n) / (2 * n), h = Math.sqrt(Math.max(0, l1 * l1 - k * k)), p = vers.clone().addScaledVector(d, -vers.dot(d)); if (p.lengthSq() < 1e-6) p.set(0, 0, 1); p.normalize();
  return { coude: a.clone().addScaledVector(d, k).addScaledVector(p, h), bout: a.clone().addScaledVector(d, n) };
}
// tenue « danse » : une tunique de la couleur du joueur, des jambes fines et des chaussons, au lieu du karategi
export async function karateka(j, ceinture = '#f7f7f7', tenue = '') {
  const D = tenue === 'danse';
  const poil = lisse({ color: POIL[j.perso] || '#e8772e' }), blanc = lisse({ color: D ? j.couleur || '#e2543b' : '#fbfbf7', roughness: D ? 0.7 : 0.92 }), bas = D ? lisse({ color: '#2b2f45', roughness: 0.75 }) : blanc, chausson = D ? lisse({ color: '#f4c9b8', roughness: 0.6 }) : poil, pli2 = lisse({ color: '#dfe3ea', roughness: 0.95 }), cein = lisse({ color: ceinture, roughness: 0.6 }), objet = new THREE.Group(), O = {};
  const buste = new THREE.Group(), basG = new THREE.Group(); objet.add(basG, buste);
  // la veste : une forme tournée, un peu aplatie, avec son col croisé
  const veste = new THREE.Mesh(new THREE.LatheGeometry([[0.001, -0.02], [0.2, -0.02], [0.185, 0.08], [0.2, 0.22], [0.232, 0.36], [0.225, 0.44], [0.17, 0.505], [0.08, 0.53], [0.001, 0.53]].map(p => new THREE.Vector2(...p)), 40), blanc); veste.scale.z = 0.7; if (D) veste.scale.x = 0.9; buste.add(veste);
  const col = (s, z) => { const c = new THREE.CatmullRomCurve3([V(s * 0.085, 0.52, 0.03), V(s * 0.1, 0.45, 0.135 + z), V(s * 0.03, 0.3, 0.165 + z), V(-s * 0.075, 0.08, 0.142 + z)]), m = new THREE.Mesh(new THREE.TubeGeometry(c, 24, 0.021, 10), pli2); buste.add(m); }; if (!D) { col(-1, 0); col(1, 0.012); }
  const gorge = new THREE.Mesh(new THREE.SphereGeometry(0.075, 20, 14), poil); gorge.position.set(0, 0.5, 0.055); buste.add(gorge);
  const jupe = new THREE.Mesh(new THREE.CylinderGeometry(0.195, 0.235, 0.2, 40, 1, true), blanc); jupe.material.side = THREE.DoubleSide; jupe.scale.z = 0.78; jupe.position.y = -0.09; if (D) { jupe.geometry.dispose(); jupe.geometry = new THREE.CylinderGeometry(0.175, 0.225, 0.13, 40, 1, true); jupe.position.y = -0.045; } basG.add(jupe); const fond = new THREE.Mesh(new THREE.SphereGeometry(D ? 0.155 : 0.175, 24, 16), bas); fond.scale.set(1.05, 0.7, 0.8); fond.position.y = -0.03; basG.add(fond);
  const tour = new THREE.Mesh(new THREE.CylinderGeometry(0.203, 0.207, 0.062, 40, 1), cein); tour.scale.z = 0.76; tour.position.y = 0.015; tour.visible = !D; basG.add(tour); const noeud = new THREE.Mesh(new THREE.SphereGeometry(0.036, 16, 12), cein); noeud.visible = !D; noeud.scale.z = 0.7; noeud.position.set(0, 0.015, 0.168); basG.add(noeud);
  [-1, 1].forEach(s => { const b = new THREE.Mesh(new THREE.BoxGeometry(0.046, 0.21, 0.014), cein); b.geometry.translate(0, -0.105, 0); b.position.set(s * 0.012, 0.01, 0.182); b.visible = !D; b.rotation.set(-0.13, 0, s * 0.24); basG.add(b); });
  // la tête du personnage, ses yeux et sa tenue de tête
  const p = await creer(Object.assign({}, j, { tenue: j.tenue && j.tenue.tete ? { tete: j.tenue.tete } : {} }), { calme: true }), tete = new THREE.Group(); p.parties.tete.parent.remove(p.parties.tete); tete.add(p.parties.tete); p.parties.tete.position.set(0, -0.06, 0); tete.scale.setScalar(0.44); tete.position.y = 0.55; buste.add(tete);
  ['G', 'D'].forEach(c => {
    const main = new THREE.Group(), poing = new THREE.Mesh(new THREE.BoxGeometry(0.098, 0.076, 0.1, 5, 5, 5), poil), q = poing.geometry.attributes.position, w = V(); for (let i = 0; i < q.count; i++) { w.fromBufferAttribute(q, i); const u = V(w.x / 0.049, w.y / 0.038, w.z / 0.05), n = Math.pow(Math.pow(Math.abs(u.x), 4) + Math.pow(Math.abs(u.y), 4) + Math.pow(Math.abs(u.z), 4), 0.25) || 1; w.divideScalar(n).multiplyScalar(1); q.setXYZ(i, w.x * 1.06, w.y * 1.06, w.z * 1.06); } poing.geometry.computeVertexNormals();
    const s = c === 'G' ? 1 : -1, pouce = new THREE.Mesh(new THREE.CapsuleGeometry(0.017, 0.045, 6, 12), poil); pouce.position.set(-s * 0.018, -0.045, 0.012); pouce.rotation.z = 1.3 * s; main.add(poing, pouce); const doigts = new THREE.Mesh(new THREE.CapsuleGeometry(0.032, 0.08, 8, 14), poil); doigts.scale.set(1.3, 1, 0.55); doigts.rotation.x = Math.PI / 2; doigts.position.z = 0.06; doigts.visible = false; main.add(doigts); O['main' + c] = main; O['doigts' + c] = doigts;
    O['haut' + c] = D ? tige(0.062, 0.05, BRAS, blanc) : tige(0.075, 0.088, BRAS, blanc); O['avant' + c] = new THREE.Group(); const manche = tige(0.07, 0.074, AVANT * 0.5, blanc), chair = D ? tige(0.036, 0.05, AVANT * 0.95, poil) : tige(0.034, 0.042, AVANT * 0.9, poil); manche.visible = !D; O['avant' + c].add(manche, chair);
    O['cuisse' + c] = D ? tige(0.088, 0.066, CUISSE, bas) : tige(0.093, 0.112, CUISSE, blanc); O['jambe' + c] = new THREE.Group(); const pant = tige(0.083, 0.092, JAMBE * 0.72, blanc), mol = D ? tige(0.066, 0.043, JAMBE, bas) : tige(0.042, 0.055, JAMBE, poil); pant.visible = !D; O['jambe' + c].add(pant, mol);
    const pied = new THREE.Group(), pl = new THREE.Mesh(new THREE.SphereGeometry(1, 24, 16), chausson); pl.scale.set(D ? 0.05 : 0.058, 0.044, D ? 0.135 : 0.105); pl.position.set(0, -0.022, D ? 0.06 : 0.045); const orteils = new THREE.Group(); [-1, 0, 1].forEach(k => { const o = new THREE.Mesh(new THREE.SphereGeometry(0.024, 14, 10), poil); o.position.set(k * 0.031, -0.03, 0.142 - Math.abs(k) * 0.012); orteils.add(o); }); orteils.visible = !D; pied.add(pl, orteils); O['pied' + c] = pied;
    ['main', 'haut', 'avant', 'cuisse', 'jambe', 'pied'].forEach(n => objet.add(O[n + c]));
  });
  objet.traverse(o => { if (o.isMesh) { o.castShadow = o.receiveShadow = true; o.frustumCulled = false; } });
  let t = 0, clin = 2;
  function poser(P, dt = 0) {
    t += dt; const souffle = Math.sin(t * 1.7) * 0.004, b = V(P.b[0], P.b[1] + souffle, P.b[2]), a = P.a, F = new THREE.Quaternion().setFromAxisAngle(HAUT, a), H = new THREE.Quaternion().setFromAxisAngle(HAUT, a + P.v), T = H.clone().multiply(_q.setFromAxisAngle(V(1, 0, 0), P.p));
    basG.position.copy(b); basG.quaternion.setFromAxisAngle(HAUT, a + P.v * 0.85); buste.position.copy(b); buste.quaternion.copy(T); tete.rotation.set(P.t - P.p * 0.25, -P.v * 0.92, 0);      // le regard reste devant
    [['G', 1], ['D', -1]].forEach(([c, s]) => {
      const m = P['m' + c], ep = V(s * EPAULE[0], EPAULE[1], 0.005).applyQuaternion(T).add(b), but = V(m[0], m[1], m[2]); but.applyQuaternion(P.p ? F.clone().multiply(_q.setFromAxisAngle(V(1, 0, 0), P.p)) : F).add(b);
      const r = pli(ep, but, BRAS, AVANT, V(...P['c' + c]).applyQuaternion(F)); entre(O['haut' + c], r.coude, ep); entre(O['avant' + c], r.coude, r.bout);
      const d = r.bout.clone().sub(r.coude).normalize(), dos = V(0, 1, 0).applyAxisAngle(d, 0); if (Math.abs(d.y) > 0.8) dos.set(0, 0, 1).applyQuaternion(F).multiplyScalar(d.y > 0 ? -1 : 1); const x = dos.clone().cross(d).normalize(), y = d.clone().cross(x).normalize(); O['main' + c].position.copy(r.bout).addScaledVector(d, 0.03); O['main' + c].quaternion.setFromRotationMatrix(_m.makeBasis(x, y, d)).multiply(_q.setFromAxisAngle(V(0, 0, 1), -s * m[3] * Math.PI));
      O['doigts' + c].visible = P.o > 0.5; O['main' + c].children[0].scale.setScalar(P.o > 0.5 ? 0.8 : 1);
      const f = P['p' + c], ha = V(s * 0.095, -0.03, 0).applyQuaternion(basG.quaternion).add(b), dir = V(Math.sin(f[3]), 0, Math.cos(f[3])), che = V(f[0], f[1] + CHEVILLE, f[2]), g = P['g' + c], g2 = pli(ha, che, CUISSE, JAMBE, g ? V(...g).applyQuaternion(F) : dir.clone().addScaledVector(HAUT, 0.05));
      entre(O['cuisse' + c], g2.coude, ha); entre(O['jambe' + c], g2.bout, g2.coude); O['pied' + c].position.copy(g2.bout); O['pied' + c].rotation.set(-f[4], f[3], 0, 'YXZ');
    });
    const T2 = p.parties.tete; clin -= dt; if (clin < -0.12) clin = 2 + Math.random() * 3; T2.children.forEach(() => { }); p.temps(dt); T2.rotation.set(0, 0, 0);
  }
  return { objet, poser, ceinture: c => cein.color.set(c), parties: O };
}
// l'entre-deux de deux poses
export function meler(A, B, k) {
  const m = (a, b) => a + (b - a) * k, l = (a, b) => a.map((x, i) => m(x, b[i])), N = (a, b, d) => a || b ? l(a || d, b || d) : null; const fa = [Math.sin(A.a), 0, Math.cos(A.a)];
  const r = { b: l(A.b, B.b), a: m(A.a, B.a), v: m(A.v, B.v), p: m(A.p, B.p), t: m(A.t, B.t), o: k < 0.5 ? A.o : B.o, gG: N(A.gG, B.gG, [0, 0.05, 1]), gD: N(A.gD, B.gD, [0, 0.05, 1]) }; ['pG', 'pD', 'mG', 'mD', 'cG', 'cD'].forEach(n => { r[n] = l(A[n], B[n]); }); return r;
}
export { THREE };
