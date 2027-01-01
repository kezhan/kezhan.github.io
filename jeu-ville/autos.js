/* The cars of the city: one drawing for each kind, shared by all. voiture(genre) is a car that can drive (wheels, lamps, its own colour) ; formes(genre) gives the same drawing in a few pieces, for the many cars that are parked.
 * genre: false a saloon, true an open car (one sees who drives), 'haute' a van, 'petite' a town car, 'taxi', 'bus'. Looking towards +z, wheels on the ground, metres. */
import { THREE, tache } from '../joueurs/promenade3d.js'; import { cote as COTE_RUE } from './cote.js?v=1';
const { PI, max, min, floor } = Math, cache = {}, brillants = [];
const mat = (c, r, m) => { const o = new THREE.MeshStandardMaterial({ color: c, roughness: r, metalness: m, envMapIntensity: 1 }); brillants.push(o); return o; }, plat = c => new THREE.MeshLambertMaterial({ color: c });
export const tole = () => mat('#ffffff', .3, .28);
export const M = { verre: mat('#1c2833', .07, .75), noir: plat('#1d2027'), gris: mat('#c4cad2', .28, .85), lum: new THREE.MeshBasicMaterial({ color: '#fff3cc' }), rouge: new THREE.MeshBasicMaterial({ color: '#a51d18' }), cuir: plat('#8d4a2c'), plaque: new THREE.MeshBasicMaterial({ color: '#f4f2e6' }), jaune: new THREE.MeshBasicMaterial({ color: '#ffd23f' }) };
export function refleter(t) { brillants.forEach(m => { m.envMap = t; m.needsUpdate = true; }); refleter.t = t; }      // the sky and the street in the paint

// several pieces in one drawing: [geometry, material name]
export function fondre(l) {
  const r = {}; l.forEach(([g, m]) => { const q = g.index ? g.toNonIndexed() : g; (r[m] = r[m] || []).push(q); }); for (const m in r) { const g = new THREE.BufferGeometry(); ['position', 'normal'].forEach(k => { const n = r[m].reduce((s, q) => s + q.attributes[k].array.length, 0), a = new Float32Array(n); let o = 0; r[m].forEach(q => { a.set(q.attributes[k].array, o); o += q.attributes[k].array.length; }); g.setAttribute(k, new THREE.BufferAttribute(a, 3)); }); r[m] = g; } return r;
}
export const boite = (w, h, d, x, y, z) => { const g = new THREE.BoxGeometry(w, h, d); g.translate(x, y, z); return g; }, tube = (r, h, x, y, z, n = 10, r2 = r) => { const g = new THREE.CylinderGeometry(r2, r, h, n); g.translate(x, y + h / 2, z); return g; };

// soft where the angle is small, sharp where it is not
function lisser(g, angle = .62) {
  const p = g.attributes.position, n = p.count, F = [], t = new Map(), a = new THREE.Vector3(), b = new THREE.Vector3(), c = new THREE.Vector3(), k = i => Math.round(p.getX(i) * 500) + ',' + Math.round(p.getY(i) * 500) + ',' + Math.round(p.getZ(i) * 500), N = new Float32Array(n * 3), s = Math.cos(angle);
  for (let i = 0; i < n; i += 3) { a.fromBufferAttribute(p, i); b.fromBufferAttribute(p, i + 1).sub(a); c.fromBufferAttribute(p, i + 2).sub(a); const f = b.clone().cross(c), l = f.length(); F.push([f.divideScalar(l || 1), l]); for (let j = 0; j < 3; j++) { const q = k(i + j); if (!t.has(q)) t.set(q, []); t.get(q).push(i / 3); } }
  for (let i = 0; i < n; i++) { const m = F[floor(i / 3)][0]; a.set(0, 0, 0); new Set(t.get(k(i))).forEach(f => { if (F[f][0].dot(m) > s) a.addScaledVector(F[f][0], F[f][1]); }); a.normalize(); N.set([a.x, a.y, a.z], i * 3); } g.setAttribute('normal', new THREE.BufferAttribute(N, 3)); return g;
}
const arrondir = (p, r = .16) => p.flatMap((q, i) => { if (!i || i === p.length - 1) return [q]; const v = [p[i - 1], p[i + 1]].map(o => { const d = Math.hypot(o[0] - q[0], o[1] - q[1]) || 1, k = min(r, d * .45) / d; return [q[0] + (o[0] - q[0]) * k, q[1] + (o[1] - q[1]) * k]; }); return [0, .33, .67, 1].map(u => [0, 1].map(c => (1 - u) * (1 - u) * v[0][c] + 2 * u * (1 - u) * q[c] + u * u * v[1][c])); });

const GENRES = {      // L half its length, w its width, e the wheels, r their size, c how the cabin leans in ; bas: the body seen from the side ; vitres, toit
  berline: { w: 1.72, e: [1.18, -1.16], r: .35, c: .3, bas: [[1.98, .3], [2.03, .52], [1.96, .7], [1.62, .82], [.88, .93], [-1.36, .97], [-1.86, .93], [-1.98, .76], [-1.98, .3]], vitres: [[1.02, .9], [.36, 1.36], [-.96, 1.38], [-1.62, .94]], toit: [[.42, 1.33], [.3, 1.43], [-.88, 1.45], [-1.08, 1.34]], porte: [.62, -.32] },
  petite: { w: 1.62, e: [1.04, -1.04], r: .34, c: .24, bas: [[1.7, .3], [1.76, .5], [1.7, .74], [1.44, .86], [.92, .97], [-1.4, 1.02], [-1.66, .92], [-1.68, .3]], vitres: [[1.12, .93], [.52, 1.46], [-1.2, 1.48], [-1.52, .98]], toit: [[.58, 1.43], [.44, 1.53], [-1.12, 1.55], [-1.34, 1.42]], porte: [.5, -.55] },
  haute: { w: 1.8, e: [1.2, -1.2], r: .36, c: .1, bas: [[1.96, .3], [2.02, .56], [1.92, .84], [1.6, 1], [1.2, 1.06], [-1.98, 1.06], [-2, .3]], vitres: [[1.58, .98], [1.02, 1.8], [.24, 1.82], [.24, 1.02]], toit: [[1.04, 1.76], [.92, 1.95], [.2, 2.02], [.2, 1.04], [-1.94, 1.04], [-1.94, 2.02], [.2, 2.02]], caisse: [[.26, 1.02], [.26, 2.02], [-1.94, 2.02], [-1.98, 1.02]], porte: [.95, .22] },
  bus: { w: 2.4, e: [2.9, -2.3], r: .46, c: .02, bas: [[5, .34], [5.06, .8], [5.02, 1.25], [-4.96, 1.25], [-5, .34]], vitres: [[5, 1.2], [4.86, 2.5], [-4.9, 2.5], [-4.94, 1.2]], toit: [[4.92, 2.46], [4.8, 2.82], [-4.8, 2.86], [-4.94, 2.46]], porte: [3.9, 2.7] }
};
export function formes(genre) {
  const n = genre === 'taxi' ? 'taxi' : genre === true ? 'ouverte' : genre === false || !GENRES[genre] ? 'berline' : genre, cle = n === 'ouverte' && COTE_RUE.gauche ? 'ouverte2' : n; if (cache[cle]) return cache[cle]; const G = GENRES[n] || GENRES.berline, ouv = n === 'ouverte', l = [];
  const lever = (g, k = G.c) => { const p = g.attributes.position; for (let i = 0; i < p.count; i++) { const y = p.getY(i); if (y > .92) p.setX(i, p.getX(i) * (1 - (y - .92) * k)); } return lisser(g); };
  const profil = (pts, w, b, trous) => { const s = new THREE.Shape(); if (trous) { s.moveTo(pts[0][0], pts[0][1]); pts.slice(1).forEach(p => s.lineTo(p[0], p[1])); [...G.e].sort((a, c) => a - c).forEach(z => { s.lineTo(z - G.r - .07, .3); s.absarc(z, G.r, G.r + .07, PI + .1, -.1, true); }); } else pts.forEach((p, i) => i ? s.lineTo(p[0], p[1]) : s.moveTo(p[0], p[1])); const g = new THREE.ExtrudeGeometry(s, { depth: w - 2 * b, bevelEnabled: true, bevelThickness: b, bevelSize: b * .7, bevelSegments: 3, curveSegments: 9 }); g.translate(0, 0, -(w - 2 * b) / 2); g.rotateY(-PI / 2); return g; };
  l.push([lever(profil(arrondir(G.bas), G.w, .1, true)), 'tole'], [boite(G.w - .22, .34, G.bas[0][0] * 1.86, 0, .4, 0), 'noir']);
  const av = max(...G.bas.map(p => p[0])) + .05, ar = min(...G.bas.map(p => p[0])) - .055;
  if (ouv) { l.push([lever(profil([[1, .95], [1.1, .95], [.56, 1.42], [.5, 1.42]], 1.4, .03)), 'verre'], [boite(1.36, .06, 1.7, 0, .99, -.36), 'noir']); const d = profil([[-1.12, .98], [-.78, .98], [-.9, 1.4], [-1.1, 1.4]], 1.2, .06); l.push([d, 'cuir'], [boite(.5, .12, .55, .33, 1.03, -.5), 'cuir'], [boite(.5, .12, .55, -.33, 1.03, -.5), 'cuir']); const v = new THREE.TorusGeometry(.17, .025, 6, 18); v.rotateX(-.5); v.translate(.33 * COTE_RUE.volant, 1.2, .3); l.push([v, 'noir']); }
  else {
    l.push([lever(profil(arrondir(G.vitres, .1), G.w - .1, .04)), 'verre'], [lever(profil(G.caisse ? [[1.04, 1.76], [.92, 1.95], [.2, 2.02], [.2, 1.8]] : arrondir(G.toit, .1), G.w - .08, .05)), 'tole']); if (G.caisse) l.push([lever(profil(G.caisse, G.w - .02, .07)), 'tole']);
    const mont = n === 'bus' ? [-3.4, -1.7, 0, 1.7, 3.3] : G.caisse ? [] : [(G.vitres[1][0] + G.vitres[2][0]) / 2]; mont.forEach(z => { const h = G.toit[0][1] - .9; l.push([lever(boite(G.w - .075, h, n === 'bus' ? .12 : .09, 0, .9 + h / 2, z)), n === 'bus' ? 'noir' : 'tole']); });
  }
  [-1, 1].forEach(x => { const X = x * (G.w / 2 - .27); const p = new THREE.SphereGeometry(.15, 12, 8); p.scale(1.25, .72, .5); p.translate(X, .66, av - .04); l.push([p, 'lum'], [boite(.36, .14, .07, X, .76, ar), 'rouge']); if (n !== 'bus') { const m = new THREE.SphereGeometry(.1, 10, 8); m.scale(1.25, .8, .7); m.translate(x * (G.w / 2 + .09), 1.02, G.vitres[0][0] - .28); l.push([m, 'tole']); }
    G.porte.forEach(z => l.push([boite(.012, .5, .016, x * (G.w / 2 + .004), .66, z), 'noir'])); l.push([boite(.03, .035, .16, x * (G.w / 2 + .006), .84, G.porte[1] + .16), 'gris'], [boite(.02, .07, (av - ar) * .5, x * (G.w / 2), .42, 0), 'noir']); });
  l.push([boite(G.w * .56, .13, .06, 0, .54, av), 'noir'], [boite(G.w * .46, .025, .06, 0, .62, av), 'gris'], [boite(.5, .11, .02, 0, .39, av + .02), 'plaque'], [boite(.5, .11, .02, 0, .56, ar), 'plaque']);
  if (n === 'taxi') l.push([boite(.42, .15, .17, 0, 1.57, -.25), 'jaune']); if (n === 'bus') l.push([boite(1.5, .24, .03, 0, 2.6, av - .11), 'jaune']);
  const f = fondre(l); f.genre = G; return (cache[cle] = f);
}
const pneus = {}; function roue(r) { if (!pneus[r]) { const p = new THREE.CylinderGeometry(r, r, .22, 20), j = new THREE.CylinderGeometry(r * .62, r * .62, .235, 20), b = [0, 1, 2, 3, 4].map(i => { const q = boite(.25, r * .5, .06, 0, r * .3, 0); q.rotateX(i * PI * .4); return [q, 'noir']; }); [p, j].forEach(g => g.rotateZ(PI / 2)); pneus[r] = fondre([[p, 'noir'], [j, 'gris'], ...b]); } return pneus[r]; }
export function roues(genre) { const G = formes(genre).genre; return { G, f: roue(G.r), l: [[-1, 0], [1, 0], [-1, 1], [1, 1]].map(([x, k]) => [x * (G.w / 2 - .1), G.r, G.e[k]]) }; }
export function voiture(genre) {
  const f = formes(genre), g = new THREE.Group(), T = tole(); if (refleter.t) T.envMap = refleter.t; const feux = M.rouge.clone(); for (const m in f) { if (m === 'genre') continue; const o = new THREE.Mesh(f[m], m === 'tole' ? T : m === 'rouge' ? feux : M[m]); o.name = m; g.add(o); } g.caisse = g.children[0];
  const r = roues(genre); g.roues = r.l.map(p => { const q = new THREE.Group(); for (const m in r.f) q.add(new THREE.Mesh(r.f[m], M[m])); q.position.set(...p); g.add(q); return q; }); const G = f.genre, o = tache(1.6); o.scale.set(G.w * .47, (G.bas[0][0] - G.bas[G.bas.length - 1][0]) * .4, 1); o.position.y = .03; g.add(o); g.couleur = c => T.color.set(c); const fins = [...g.children.filter(c => /gris|plaque|noir|cuir/.test(c.name)), ...g.roues.map(q => q.children[1])], menus = [...g.children.filter(c => /lum|rouge|jaune/.test(c.name)), ...g.roues]; g.loin = k => { if (g.l !== k) { g.l = k; fins.forEach(c => { c.visible = k < 1; }); menus.forEach(c => { c.visible = k < 2; }); } };      /* 1: a little far, 2: far */ g.freine = oui => { if (g.f !== oui) { g.f = oui; feux.color.set(oui ? '#ff3b2f' : '#a51d18'); } }; return g;
}
