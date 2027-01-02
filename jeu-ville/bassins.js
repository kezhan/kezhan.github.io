/* The pools and the fountains. The map knows where the water is, in squares of a metre: here each small one gets a stone rim and real water, and the fountain of the place du Châtelet its column (the map only had its outline, and the city made a house of it).
 *   const B = bassins(v, S, scene, tiles) ; B.temps(t, pos) ; B.nuit(n) ; B.liste [{ x, z, r, n }] */
import { THREE } from '../joueurs/promenade3d.js'; import { mergeGeometries } from '../ile-des-jeux/lib/BufferGeometryUtils.js';
const { sin, cos, abs, max, min, PI, hypot, sqrt } = Math;
const PALMIER = [387, -28];      // place du Châtelet, in the metres of the Paris map

// the squares of water that touch, when they are few: not the river
function mares(v, S) {
  const { W, H } = v, vu = new Uint8Array(4 * W * H), L = 2 * W, out = [], k = (x, z) => (z + H) * L + x + W, eau = (x, z) => x >= -W && x < W && z >= -H && z < H && S.case_(x + .5, z + .5) === 4;
  for (let z = -H; z < H; z++) for (let x = -W; x < W; x++) { if (vu[k(x, z)] || !eau(x, z)) continue; const f = [[x, z]], l = []; vu[k(x, z)] = 1; while (f.length) { const q = f.pop(); l.push(q); for (const [i, j] of [[1, 0], [-1, 0], [0, 1], [0, -1]]) { const a = q[0] + i, b = q[1] + j; if (eau(a, b) && !vu[k(a, b)]) { vu[k(a, b)] = 1; f.push([a, b]); } } } if (l.length > 11 && l.length < 2600) out.push({ l, eau }); }
  return out;
}
// the outline: round when the squares say so, otherwise followed edge by edge and smoothed
function tour({ l, eau }) {
  let a = 1e9, b = -1e9, c = 1e9, d = -1e9; l.forEach(([x, z]) => { a = min(a, x); b = max(b, x + 1); c = min(c, z); d = max(d, z + 1); }); const w = b - a, h = d - c, x = (a + b) / 2, z = (c + d) / 2;
  if (abs(w - h) < 2.5 && abs(l.length / (w * h) - PI / 4) < .07) { const r = sqrt(l.length / PI); return { x, z, r, rond: true, p: Array.from({ length: 64 }, (_, i) => [x + r * sin(i * PI / 32), z + r * cos(i * PI / 32)]) }; }
  const E = new Map(), met = (p, q) => E.set(p.join(), q); l.forEach(([i, j]) => { if (!eau(i, j - 1)) met([i, j], [i + 1, j]); if (!eau(i + 1, j)) met([i + 1, j], [i + 1, j + 1]); if (!eau(i, j + 1)) met([i + 1, j + 1], [i, j + 1]); if (!eau(i - 1, j)) met([i, j + 1], [i, j]); });
  let p = []; while (E.size) { const s = E.keys().next().value, t = []; let k = s; while (E.has(k)) { const q = E.get(k); E.delete(k); t.push(q); k = q.join(); } if (t.length > p.length) p = t; }
  for (let n = 0; n < 3; n++) p = p.map((q, i) => { const o = p[(i + p.length - 1) % p.length], s = p[(i + 1) % p.length]; return [(o[0] + 2 * q[0] + s[0]) / 4, (o[1] + 2 * q[1] + s[1]) / 4]; }); if (p.length > 40) p = p.filter((_, i) => i % 2 === 0); return { x, z, r: max(w, h) / 2, p };
}
const teinte = (g, c) => { g = g.index ? g.toNonIndexed() : g; g.deleteAttribute('uv'); const C = new THREE.Color(c), n = g.attributes.position.count, K = new Float32Array(n * 3); for (let i = 0; i < n; i++) K.set([C.r, C.g, C.b], i * 3); g.setAttribute('color', new THREE.BufferAttribute(K, 3)); return g; };
const PIERRE = '#d9cfb8', PIERRE2 = '#c6b999', OR = '#e8b93c';
// a rim: outside, top, inside
function margelle(p, y, sol, e = .34) { const P = [], n = p.length, N = p.map((q, i) => { const a = p[(i + n - 1) % n], b = p[(i + 1) % n], d = hypot(b[0] - a[0], b[1] - a[1]) || 1; return [(b[1] - a[1]) / d, -(b[0] - a[0]) / d]; }); let aire = 0; p.forEach((q, i) => { const b = p[(i + 1) % n]; aire += q[0] * b[1] - b[0] * q[1]; }); const s = aire > 0 ? 1 : -1, o = (i, r) => [p[i][0] + N[i][0] * r * s, p[i][1] + N[i][1] * r * s];
  const Y = i => typeof y === 'number' ? y : y(...p[i]), q = (a, b, c, d) => P.push(...a, ...b, ...c, ...a, ...c, ...d); for (let i = 0; i < n; i++) { const j = (i + 1) % n, A = o(i, .22), B = o(j, .22), C = o(i, .22 - e), D = o(j, .22 - e), y0 = Y(i), y1 = Y(j), ya = min(y0 - .1, sol(...A)) - .1, yb = min(y1 - .1, sol(...B)) - .1; q([A[0], ya, A[1]], [B[0], yb, B[1]], [B[0], y1, B[1]], [A[0], y0, A[1]]); q([A[0], y0, A[1]], [B[0], y1, B[1]], [D[0], y1, D[1]], [C[0], y0, C[1]]); q([C[0], y0, C[1]], [D[0], y1, D[1]], [D[0], y1 - .5, D[1]], [C[0], y0 - .5, C[1]]); }
  const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.computeVertexNormals(); return teinte(g, PIERRE); }

/* The Fontaine du Palmier: two basins, four sphinxes that spit water, four standing figures, a palm-tree column with its bands, and the gilded Victory. About 22 metres today. */
function palmier() {
  const G = [], m = (g, c, x = 0, y = 0, z = 0, r) => { if (r) g.rotateY(r); g.translate(x, y, z); G.push(teinte(g, c)); }, cyl = (a, b, h, n = 32) => new THREE.CylinderGeometry(a, b, h, n), B = (w, h, d) => new THREE.BoxGeometry(w, h, d), S = (r, k = [1, 1, 1]) => { const s = new THREE.SphereGeometry(r, 16, 12); s.scale(...k); return s; }, L = (p, n = 36) => new THREE.LatheGeometry(p.map(q => new THREE.Vector2(...q)), n);
  m(L([[4.1, 0], [4.15, .5], [3.9, .7], [3.95, 1.25], [4.35, 1.4], [4.35, 1.6], [4, 1.6], [3.9, 1.3], [0, 1.25]], 48), PIERRE);      // the upper basin
  m(B(2.9, 2.2, 2.9), PIERRE, 0, 2.3, 0); m(B(3.3, .3, 3.3), PIERRE2, 0, 1.45, 0); m(B(3.3, .28, 3.3), PIERRE2, 0, 3.45, 0); m(B(2.5, .5, 2.5), PIERRE, 0, 3.8, 0);
  for (let i = 0; i < 4; i++) { const a = PI / 4 + i * PI / 2, R = (g, c, x, y, z) => { g.translate(x, y, z); g.rotateY(a); G.push(teinte(g, c)); };      // the sphinxes lie on the corners, looking out
    R(B(1, 1.7, 1.9), PIERRE2, 0, .85, 4.75); R(S(.42, [.95, .82, 1.9]), PIERRE, 0, 2.05, 4.65); R(S(.36, [1.15, 1.1, .9]), PIERRE, 0, 2.15, 4.05); [-.24, .24].forEach(x => R(new THREE.CapsuleGeometry(.11, .6, 4, 10).rotateX(PI / 2), PIERRE, x, 1.82, 5.45)); R(S(.28, [1, 1.15, 1]), PIERRE, 0, 2.72, 5.2); R(L([[.5, -.42], [.42, -.1], [.36, .2], [.2, .34], [0, .36]], 20), PIERRE2, 0, 2.72, 5.08);
    const b = i * PI / 2, F = (g, c, x, y, z) => { g.translate(x, y, z); g.rotateY(b); G.push(teinte(g, c)); };      // the figures stand on the four faces, hand in hand around the column
    F(L([[.36, 0], [.33, .5], [.25, 1.05], [.2, 1.25], [.26, 1.6], [.2, 1.85], [.07, 1.95], [0, 1.95]], 20), PIERRE, 0, 4.05, 1); F(S(.16, [1, 1.2, 1]), PIERRE, 0, 6.16, 1); F(S(.17, [1.08, .8, 1.08]), PIERRE2, 0, 6.24, .96); [-1, 1].forEach(s => { const g = new THREE.CapsuleGeometry(.065, .62, 4, 8); g.rotateZ(s * 1.05); F(g, PIERRE, s * .52, 5.5, .88); }); }
  m(L([[.95, 0], [.95, .25], [.78, .45], [.7, .6], [.66, 3], [.6, 7.6], [.62, 7.7]], 32), PIERRE, 0, 4.05, 0); [1.6, 3, 4.4, 5.8].forEach(y => { m(L([[.69, -.16], [.76, -.1], [.76, .1], [.69, .16]], 32), OR, 0, 4.05 + y + .9, 0); });
  for (let k = 0; k < 3; k++) for (let i = 0; i < 12; i++) { const g = new THREE.SphereGeometry(.5, 8, 8); g.scale(.3, 1.35, .11); g.translate(0, .55, 0); g.rotateX(.22 + k * .2); g.translate(0, 11.5 + k * .1, .5); g.rotateY((i + k * .5) * PI / 6); G.push(teinte(g, k === 1 ? PIERRE2 : PIERRE)); }      // the palm leaves that gave it its name
  m(cyl(1.15, .95, .22), PIERRE2, 0, 12.75, 0); m(cyl(.5, .6, .9), PIERRE, 0, 13.25, 0); m(S(.42), PIERRE, 0, 13.9, 0);
  m(L([[.36, 0], [.34, .3], [.26, 1], [.2, 1.3], [.25, 1.62], [.2, 1.9], [.07, 2], [0, 2]], 20), OR, 0, 14.2, 0); m(S(.17, [1, 1.2, 1]), OR, 0, 16.42, 0);
  [-1, 1].forEach(s => { const a = new THREE.CapsuleGeometry(.07, .95, 4, 8); a.rotateZ(-s * .62); m(a, OR, s * .5, 16.42, .05); const t = new THREE.TorusGeometry(.26, .05, 8, 22); m(t, OR, s * .86, 17.1, .05); for (let i = 0; i < 4; i++) { const w = new THREE.SphereGeometry(.5, 8, 8); w.scale(.16, 1 - i * .13, .05); w.translate(0, -.34 + i * .05, 0); w.rotateZ(s * (.5 + i * .34)); m(w, OR, s * .16, 16.05, -.2); } });
  const g = mergeGeometries(G), q = g.attributes.position; for (let i = 0; i < q.count; i++) q.setY(i, q.getY(i) + 4.2 * max(0, min(1, (q.getY(i) - 6.6) / 4.4))); return g;      // the shaft is taller than it was first drawn
}
// a jet of water from the mouth of each sphinx into the basin below
function jets(y) { const G = []; for (let i = 0; i < 4; i++) { const c = new THREE.QuadraticBezierCurve3(new THREE.Vector3(0, 2.62, 5.48), new THREE.Vector3(0, 2.6, 6.05), new THREE.Vector3(0, y, 6.3)); const g = new THREE.TubeGeometry(c, 12, .055, 7); g.rotateY(PI / 4 + i * PI / 2); G.push(g); } return mergeGeometries(G); }

export function bassins(v, S, scene, tuiles) {
  const t = { value: 0 }, liste = [], rims = [], eaux = [], me = new THREE.MeshPhongMaterial({ color: '#5cb9d6', shininess: 90, specular: '#9fc3cf' });
  me.onBeforeCompile = s => { s.uniforms.t = t; s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\nvarying vec2 vQ;').replace('#include <begin_vertex>', '#include <begin_vertex>\nvQ = position.xz;'); s.fragmentShader = s.fragmentShader.replace('#include <common>', '#include <common>\nuniform float t; varying vec2 vQ; float on(vec2 p){ return sin(p.x * 2.1 + t * 1.3) * .5 + sin(p.y * 2.7 - t + p.x) * .5 + sin((p.x + p.y) * 4.3 + t * 2.1) * .3; }').replace('#include <normal_fragment_maps>', '{ float e = .15, k = exp(-length(fwidth(vQ)) * 2.) * .05; normal = normalize(normal + (viewMatrix * vec4(on(vQ) - on(vQ + vec2(e, 0.)), 0., on(vQ) - on(vQ + vec2(0., e)), 0.)).xyz * k / e); }'); };
  for (const q of mares(v, S)) { const b = tour(q), h = b.p.map(a => S.terre(a[0], a[1])), y0 = min(...h), y1 = max(...h); if (b.p.length < 8) continue; if (y1 - y0 > 1.3) { if (!b.p.some(a => [0, 1, 2, 3].some(k => S.case_(a[0] + [2, -2, 0, 0][k], a[1] + [0, 0, 2, -2][k]) === 2))) rims.push(margelle(b.p, (x, z) => S.terre(x, z) + .22, (x, z) => S.terre(x, z))); continue; }      // on uneven ground the rim follows it, and the water stays the one of the picture ; never across a street
    const pal = hypot(b.x - PALMIER[0], b.z - PALMIER[1]) < 3, y = y1 + (pal ? .5 : .32), ye = y - .16; rims.push(margelle(b.p, y, (x, z) => S.terre(x, z)));
    const f = new THREE.ShapeGeometry(new THREE.Shape(b.p.map(a => new THREE.Vector2(a[0], -a[1])))); f.rotateX(-PI / 2); f.translate(0, ye, 0); f.deleteAttribute('uv'); eaux.push(f); liste.push({ x: b.x, z: b.z, r: b.r, n: q.l.length });
    if (pal) { const g = palmier(); g.translate(b.x, y1, b.z); rims.push(g); const u = new THREE.CircleGeometry(4, 40); u.rotateX(-PI / 2); u.translate(b.x, y1 + 1.5, b.z); u.deleteAttribute('uv'); eaux.push(u); const j = new THREE.Mesh(jets(.34), new THREE.MeshBasicMaterial({ color: '#d8f1fa', transparent: true, opacity: .75 })); j.position.set(b.x, y1, b.z); scene.add(j);
      // the house the map had put there goes away
      tuiles.forEach(o => { const P = o.geometry.attributes.position, I = o.geometry.index, k = o.scale.x; let n = 0; for (let i = 0; i < I.count; i += 3) { let d = 0; for (let e = 0; e < 3; e++) { const a = I.getX(i + e); d = max(d, hypot(P.getX(a) * k - b.x, P.getZ(a) * k - b.z)); } if (d < 6.9) { I.setX(i + 1, I.getX(i)); I.setX(i + 2, I.getX(i)); n++; } } if (n) I.needsUpdate = true; }); } }
  if (rims.length) { const m = new THREE.Mesh(mergeGeometries(rims.map(g => { g.index && (g = g.toNonIndexed()); return g; })), new THREE.MeshLambertMaterial({ vertexColors: true, side: THREE.DoubleSide })); m.castShadow = m.receiveShadow = true; const e = new THREE.Mesh(mergeGeometries(eaux.map(g => g.index ? g.toNonIndexed() : g)), me); e.receiveShadow = true; scene.add(m, e); }
  return { liste, temps(x) { t.value = x; }, nuit(n) { me.color.set('#5cb9d6').lerp(new THREE.Color('#1b3350'), n); } };
}
