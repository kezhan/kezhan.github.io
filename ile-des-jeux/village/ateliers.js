/* The five small scenes of the bread story in 3D: the wheat (in the real field), then the mill cut open, the bakehouse, the shop and the table (modeles/ateliers.bin, made by outils/ateliers.py).
 *   const A = await atelier(monde, 'farine', { calme, boulanger }) ;  A.debut(n) ; A.progres(n, 0..1, x, y) ; A.fin(n) ; A.duree(n) ; A.cible(n) = where the finger should go, on the screen ; A.sortir() */
import { charger, geometrie, THREE } from './monde.js?v=4';
const { sin, cos, min, max, PI, atan, hypot, exp, pow } = Math, V = (x, y, z) => new THREE.Vector3(x, y, z), lisse = t => (t = min(1, max(0, t)), t * t * (3 - 2 * t)); let fichier = null;
export const precharger = () => fichier || (fichier = charger('ateliers.bin').catch(e => { fichier = null; throw e; }));

const VUES = {      // where the eye stands, what it looks at, half the width and half the height that must be seen
  farine: { nom: 'moulin', oeil: [-4.6, 4.6, 10.5], vise: [-.75, 1.95, 0], l: 3.1, h: 2.75, fond: '#cdeaf8' },
  pate: { nom: 'fournil', oeil: [-.5, 3.0, 6.4], vise: [-.35, 1.35, .1], l: 2.1, h: 1.5, fond: '#f6e3c4' },
  achat: { nom: 'boutique', oeil: [0, 2.35, 5.2], vise: [.1, 1.42, 0], l: 1.75, h: 1.35, fond: '#fbe8cb' },
  table: { nom: 'table', oeil: [0, 3.6, 4.1], vise: [0, .95, .05], l: 1.6, h: 1.25, fond: '#fdeec4' }
};
const LEVER = { oeil: [-.7, 2.6, 5.4], vise: [-.6, 1.6, .1], l: 1.5, h: 1.25 }, FOUR = { oeil: [.6, 2.6, 5.6], vise: [1.1, 1.3, -.2], l: 1.75, h: 1.3 };

export async function atelier(monde, id, o) {
  if (id === 'ble') return ble(monde, o); const f = await precharger(), D = VUES[id], scene = new THREE.Scene(), cam = new THREE.PerspectiveCamera(40, 1, .2, 80), M = {}, lieu = f.t.mobiles, jette = [];
  scene.background = new THREE.Color(D.fond); scene.environment = monde.scene.environment; scene.environmentIntensity = .5; const s = new THREE.DirectionalLight('#ffeccf', 2.3); s.position.set(-.5, 1.05, .95); scene.add(s, new THREE.HemisphereLight('#eaf4ff', '#d8b48c', 2.2));
  const add = (g, m, p) => { const x = new THREE.Mesh(g, m); if (p) x.position.set(...p); scene.add(x); jette.push(g); return x; }; add(geometrie(f, D.nom), monde.peinture(`void main(){ gl_FragColor = vec4(vC.rgb * vC.rgb * ${f.t.echelle.toFixed(2)}, 1.);\n#include <tonemapping_fragment>\n#include <colorspace_fragment>\n}`));
  const piece = n => M[n] = add(geometrie(f, 'av_' + n), monde.mVive, lieu[n]); let vue = D, t0 = 0, tenu = null; const O = V(...D.oeil), R = V(...D.vise), S = { l: D.l, h: D.h };
  const A = { scene, cam, etat: { p: 0, n: 0 }, debut(n) { this.etat = { p: 0, n }; if (this.surDebut) this.surDebut(n); }, progres(n, p, x, y) { this.etat.p = p; if (this.surProgres) this.surProgres(n, p, x, y); }, fin(n) { this.etat.p = 1; if (this.surFin) this.surFin(n); }, duree: () => 1500, chaque: null,
    cible(n) { const c = this.ou ? this.ou(n) : D.vise; return ecran(V(...c)); }, sortir() { monde.montrer(null); jette.forEach(g => g.dispose()); },
    pas(dt, t, W, H, z) {      // the frame shows the whole set in the part of the screen that is free
      z = z || { x: 0, y: 0, w: W, h: H }; const k = o.calme ? 1 : 1 - exp(-dt * 3); O.lerp(V(...vue.oeil), k); R.lerp(V(...vue.vise), k); S.l += (vue.l - S.l) * k; S.h += (vue.h - S.h) * k; const d = O.distanceTo(R);
      cam.aspect = W / H; cam.fov = min(80, 2 * atan(max(S.h * H / z.h, S.l * H / z.w) / d) * 180 / PI); cam.position.copy(O); cam.lookAt(R); cam.setViewOffset(W, H, W / 2 - (z.x + z.w / 2), H / 2 - (z.y + z.h / 2), W, H); cam.updateProjectionMatrix(); cam.updateMatrixWorld(); t0 += dt; if (this.chaque) this.chaque(dt, t0, this.etat); if (tenu) tenu.temps ? tenu.temps(dt) : tenu.avance(dt); } };
  const ecran = p => { const [W, H] = monde.taille(); p.project(cam); return { x: (p.x + 1) / 2 * W, y: (1 - p.y) / 2 * H }; };
  // the player, or the baker, stands in the set
  const heros = (x, y, z, a, e) => { const h = monde.heros; h.objet.position.set(x, y, z); h.objet.rotation.y = a; h.objet.scale.setScalar(e); h.objet.visible = true; scene.add(h.objet); h.jouer('attend'); tenu = h; };
  const boulanger = (x, z, a) => { if (o.boulanger) o.boulanger().then(h => { if (!h || tenu) return; h.objet.position.set(x, 0, z); h.objet.rotation.y = a; h.objet.scale.setScalar(.94 * (h.e0 || (h.e0 = h.objet.scale.x))); scene.add(h.objet); tenu = h; }).catch(() => 0); };
  const LISSE = { roughness: 1 };

  if (id === 'farine') {
    ['roue', 'lanterne', 'meule', 'vanne'].forEach(piece); M.roue.rotation.order = 'YXZ'; let v = 0, coule = { value: 0 }, plein = 0; const y0 = M.vanne.position.y, blanc = g => { g.setAttribute('color', new THREE.Float32BufferAttribute(new Array(g.attributes.position.count * 4).fill(1), 4)); return g; };
    const eau = monde.peinture(`uniform float coule; void main(){ float n = br(vec2(vP.x * 2.2, (vP.z - coule) * .9)) * .6 + br(vec2(vP.x * 6., (vP.z - coule * 1.2) * 2.2)) * .4; vec3 c = mix(vec3(.10,.46,.68), vec3(.30,.70,.84), smoothstep(.3,.7,n)); c = mix(c, vec3(.95,.99,1.), smoothstep(.62,.7,n) * .8); gl_FragColor = vec4(c, 1.);\n#include <tonemapping_fragment>\n#include <colorspace_fragment>\n}`, { coule });
    const haut = add(blanc(new THREE.BoxGeometry(1.5, .1, .95).translate(-2.6, .1, -2.42)), eau), bas = add(blanc(new THREE.BoxGeometry(1.5, .06, 5.0).translate(-2.6, -.5, .55)), eau), lame = add(blanc(new THREE.BoxGeometry(1.46, .9, .1).translate(-2.6, -.38, -1.86)), eau); lame.visible = false;
    const gr = new THREE.IcosahedronGeometry(.045, 0), farine = new THREE.InstancedMesh(gr, new THREE.MeshLambertMaterial({ color: '#fffaf0' }), 40), m4 = new THREE.Matrix4(), q = new THREE.Quaternion(); farine.frustumCulled = false; farine.count = 0; scene.add(farine); const tas = add(new THREE.SphereGeometry(.26, 16, 8), new THREE.MeshLambertMaterial({ color: '#fffaf0' }), [1.5, .8, .4]); tas.scale.set(1, .05, 1);
    A.ou = () => [-2.6, 1.75, -1.95]; A.duree = () => 4200;
    A.chaque = (dt, t, e) => { M.vanne.position.y += (y0 + e.p * 1.15 - M.vanne.position.y) * min(1, dt * 8); v += (lisse(e.p) - v) * min(1, dt * .9); coule.value += dt * (.25 + v * 2.6); bas.position.y = v * .34; lame.visible = e.p > .08; lame.scale.y = .4 + .6 * e.p; lame.position.y = -.16 * (1 - e.p);
      const w = (o.calme ? .35 : 1) * v * dt; M.roue.rotation.x -= w * 1.0; M.lanterne.rotation.y -= w * 3; M.meule.rotation.y -= w * 3; if (v > .45) plein = min(1, plein + dt * .22); tas.scale.y = .05 + plein * .75; tas.position.y = .8 + plein * .06; farine.count = v > .45 ? 40 : 0; for (let i = 0; i < farine.count; i++) { const k = (t * .9 + i / 40) % 1, a = min(1, k * 1.7), b = max(0, k * 1.7 - 1) / .7; m4.compose(V(.45 + a * 1.0 + sin(i * 9) * .05, 2.55 - a * 1.2 - b * b * .5, .15 + a * .22 + cos(i * 7) * .06), q, V(1, 1, 1)); farine.setMatrixAt(i, m4); } farine.instanceMatrix.needsUpdate = true; };
  }
  if (id === 'pate') {
    ['pate', 'miche', 'cru', 'torchon', 'pelle', 'feu'].forEach(piece); const { pate, miche, cru, torchon, pelle, feu } = M; feu.material = new THREE.MeshBasicMaterial({ color: '#ffa02e' }); miche.visible = cru.visible = torchon.visible = false; const mN = new THREE.MeshBasicMaterial({ color: '#2b2c36' }), aig = [[.15, .035], [.23, .024]].map(([l, e]) => add(new THREE.BoxGeometry(e, l, .02).translate(0, l / 2, 0), mN, [-.2, 2.4, -1.52])); let tour = 0, cuit = -1;
    const terrine = add(new THREE.CylinderGeometry(.62, .7, .014, 28), new THREE.MeshLambertMaterial({ color: '#fdf8ea' }), [-.75, .925, .45]); terrine.scale.z = .75; const lueur = new THREE.PointLight('#ff8a35', 6, 4); lueur.position.set(1.95, 1.4, -.2); scene.add(lueur); boulanger(.02, -.78, -.15); const pz = pelle.position.z;
    A.surDebut = n => { vue = n === 0 ? D : n === 1 ? LEVER : FOUR; if (n === 1) { torchon.visible = true; } if (n === 2) { torchon.visible = pate.visible = false; cru.visible = true; cru.position.set(1.95, .99, pz); } };
    A.ou = n => n === 0 ? [-.75, 1.15, .45] : n === 1 ? [-.75, 1.4, .45] : [1.95, 1.2, .7]; A.duree = n => n === 2 ? 3600 : n === 1 ? 1700 : 900; A.surFin = n => { if (n === 2) cuit = 0; if (n === 1) setTimeout(() => { if (A.etat.n === 1) torchon.visible = false; }, 700); };
    A.chaque = (dt, t, e) => { feu.scale.set(1 + sin(t * 9) * .05, 1 + sin(t * 7 + 1) * .12, 1); lueur.intensity = 5.5 + sin(t * 11); let g = 1;
      if (e.n === 0) { const a = e.p * 16, w = e.p < 1 ? .16 : 0; pate.scale.set(.8 + .2 * e.p + w * sin(a), .75 + .25 * e.p - w * .6 * sin(a), .8 + .2 * e.p + w * cos(a)); pate.rotation.y = a * .4; }
      if (e.n === 1) { g = 1 + .5 * lisse(e.p); pate.scale.setScalar(g); torchon.scale.set(1 + .1 * e.p, g * .95, 1 + .1 * e.p); tour = e.p; }
      if (e.n === 2) { const k = cuit < 0 ? lisse(e.p) : 1; let z = pz - 1.35 * k; if (cuit >= 0) { cuit += dt; const b = lisse((cuit - 1.5) / 1.1); z += 1.35 * b; if (cuit > 1.4) { cru.visible = false; miche.visible = true; } } pelle.position.z = z; [cru, miche].forEach(x => x.position.set(1.95, .99, z)); }
      aig[1].rotation.z = -tour * 2 * PI; aig[0].rotation.z = -(9 + tour) * PI / 6; };
  }
  if (id === 'achat') {
    piece('achat'); boulanger(-.05, -.72, 0); const or = new THREE.MeshStandardMaterial({ color: '#f0c34e', roughness: .35, metalness: .3 }), gris = new THREE.MeshStandardMaterial({ color: '#d9dde2', roughness: .35, metalness: .3 }), P = []; let nb = 0, vendu = 0; for (let i = 0; i < 8; i++) { const m = add(new THREE.CylinderGeometry(.075, .075, .016, 20), i % 2 ? or : gris, [.75 + .12 * cos(i * 2.4), 1.05 + .017 * i, .52 + .1 * sin(i * 2.4)]); m.visible = false; m.rotation.set(.08 * sin(i), 0, .1 * cos(i)); P.push(m); }
    A.ou = () => [.75, 1.1, .52]; A.surProgres = (n, k) => { nb = k; }; A.surFin = () => { vendu = .001; if (tenu && tenu.geste) tenu.geste('Interact', 1.1); }; A.duree = () => 1700; const p0 = M.achat.position.clone();
    A.chaque = dt => { P.forEach((m, i) => { m.visible = i < nb; }); if (vendu) { vendu = min(1, vendu + dt * .8); const k = lisse(vendu); M.achat.position.set(p0.x, p0.y + .25 * sin(k * PI) + .1 * k, p0.z + 1.5 * k); M.achat.scale.setScalar(1 + .25 * k); } };
  }
  if (id === 'table') {
    const g = geometrie(f, 'av_quart'), Q = [0, 1, 2, 3].map(i => { const m = add(g, monde.mVive, lieu.quart); m.rotation.y = i * PI / 2; return m; }), c = V(...lieu.quart); let sert = 0; const ec = [0, 0]; heros(0, .34, -1.12, 0, .8);
    A.ou = () => [0, 1.35, .2]; A.duree = () => 2300; A.surFin = () => { sert = .001; monde.heros.jouer('saute'); };
    A.chaque = (dt, t, e) => { [0, 1].forEach(i => { const v = e.p >= .5 * (i + 1) - .01 ? 1 : 0; ec[i] += (v - ec[i]) * min(1, dt * 7); }); if (sert) sert = min(1, sert + dt * .8); const k = lisse(sert); Q.forEach((m, i) => { const a = -(i * PI / 2) + PI / 4 * -1, dx = cos(a) < 0 ? -1 : 1, dz = sin(a) < 0 ? -1 : 1; m.position.set(c.x + dx * (.05 * ec[0] + .6 * k), c.y - .02 * k + .45 * sin(k * PI), c.z + dz * (.05 * ec[1] + .6 * k)); m.scale.setScalar(1 - .22 * k); }); };
  }
  cam.position.copy(O); monde.montrer(A); A.pas(.001, 0, ...monde.taille(), o.zone && o.zone()); return A;
}

// the wheat: in the real field, a corner is left uncut for the child; tufts fall under the finger, the sheaf stands up at the end
async function ble(monde, o) {
  const N = 24, L = [], g = monde.geo('ble'), m = new THREE.InstancedMesh(g, monde.mBle, N), M4 = new THREE.Matrix4(), Q = new THREE.Quaternion(), X = V(1, 0, 0), Y = V(0, 1, 0); m.frustumCulled = false; m.setColorAt(0, new THREE.Color(1, 1, 1));
  for (let i = 0; i < N; i++) { const c = i % 8, l = Math.floor(i / 8); L.push({ x: 57.9 + c * .6 + (l % 2) * .3, z: 8.6 - l * .62, a: i * 1.3, c: 0, v: false }); m.setColorAt(i, new THREE.Color(1, 1, 1)); } monde.ajouter(m);
  const gerbe = [0, 1].map(i => { const x = monde.ajouter(new THREE.Mesh(monde.geo('gerbe'), monde.mBle)); x.position.set(59.2 + i * 1.7, 0, 7.5); x.rotation.y = i; x.visible = false; return x; }); let fin = 0;
  const pas = (t, dt) => { L.forEach((b, i) => { if (b.v && b.c < 1) b.c = min(1, b.c + dt * 3.2); const k = lisse(b.c); M4.compose(V(b.x, 0, b.z + k * .3), Q.setFromAxisAngle(Y, b.a).premultiply(new THREE.Quaternion().setFromAxisAngle(X, k * 1.5)), V(1.45, fin > .4 ? .0001 : 1.45, 1.45)); m.setMatrixAt(i, M4); }); m.instanceMatrix.needsUpdate = true; if (fin) { fin += dt; const k = lisse(fin / .7); gerbe.forEach(x => { x.visible = true; x.scale.setScalar(.4 + .85 * k); }); } }; monde.suivis.push(pas);
  const oeil = V(60.1, 2.7, 2.6), vise = V(60.1, .75, 8.4); monde.vue({ oeil, vise, f: 46, debout: 1.5 });
  return { debut() {}, progres(n, p, x, y) { if (x !== undefined) L.forEach(b => { const e = monde.ecran(b.x, .8, b.z), r = Math.max(34, innerWidth * .05); if (hypot(e.x - x, e.y - y) < r) b.v = true; }); let faits = L.filter(b => b.v).length, voulu = Math.floor(p * N); for (const b of L) { if (faits >= voulu) break; if (!b.v) { b.v = true; faits++; } } }, fin() { L.forEach(b => { b.v = true; }); fin = .001; }, duree: () => 1900,
    cible: () => { const e = monde.ecran(60.1, .9, 8.1); return { x: e.x, y: e.y }; }, sortir() { monde.suivis.splice(monde.suivis.indexOf(pas), 1); m.removeFromParent(); m.dispose(); gerbe.forEach(x => x.removeFromParent()); monde.vue('rue'); } };
}
