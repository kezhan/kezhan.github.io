/* Heaps of triangles: everything that shares a material goes in one heap, drawn in one go. Used by cathedrale.js, dedans.js and ile.js.
 * tas() collects; pan(x, y, z, nx, nz) is a wall seen from the front: s to the right, y up, d towards the one who looks. */
import { THREE, V } from '../joueurs/promenade3d.js?v=10';
const { sin, cos, asin, PI, hypot } = Math, Y = V(0, 1, 0);
export const pan = (x, y, z, nx, nz) => new THREE.Matrix4().makeBasis(V(nz, 0, -nx), Y, V(nx, 0, nz)).setPosition(x, y, z);
export function tas() {
  const p = [], n = [], c = [], u = [], a = V(), T = {};
  T.triangles = () => p.length / 9;
  T.tri = (A, B, C, t = 1, uv) => { const ux = B[0] - A[0], uy = B[1] - A[1], uz = B[2] - A[2], vx = C[0] - A[0], vy = C[1] - A[1], vz = C[2] - A[2]; let nx = uy * vz - uz * vy, ny = uz * vx - ux * vz, nz = ux * vy - uy * vx; const l = hypot(nx, ny, nz); if (l < 1e-9) return T; nx /= l; ny /= l; nz /= l; [A, B, C].forEach((q, i) => { p.push(q[0], q[1], q[2]); n.push(nx, ny, nz); const k = Array.isArray(t) ? t[i] : t; c.push(k, k, k); if (uv) u.push(uv[i][0], uv[i][1]); else u.push(0, 0); }); return T; };
  T.quad = (A, B, C, D, t = 1, uv) => { const k = Array.isArray(t) ? t : [t, t, t, t]; T.tri(A, B, C, [k[0], k[1], k[2]], uv && [uv[0], uv[1], uv[2]]); T.tri(A, C, D, [k[0], k[2], k[3]], uv && [uv[0], uv[2], uv[3]]); return T; };
  /* a box between two corners ; bas: also draw what is underneath */
  T.boite = (x0, y0, z0, x1, y1, z1, t = 1, M = null, bas = false) => { const f = (a, b, c) => { if (!M) return [a, b, c]; const v = V(a, b, c).applyMatrix4(M); return [v.x, v.y, v.z]; }, A = f(x0, y0, z0), B = f(x1, y0, z0), C = f(x1, y0, z1), D = f(x0, y0, z1), E = f(x0, y1, z0), F = f(x1, y1, z0), G = f(x1, y1, z1), H = f(x0, y1, z1); T.quad(D, C, G, H, t); T.quad(B, A, E, F, t); T.quad(C, B, F, G, t); T.quad(A, D, H, E, t); T.quad(H, G, F, E, t); if (bas) T.quad(A, B, C, D, t * .8); return T; };
  /* a wall cut out of a sheet: contour and holes in metres [s, y], from depth d0 to d1, in the frame M */
  T.plaque = (contour, trous, d0, d1, M, t = 1, seg = 1) => { const S = new THREE.Shape(contour.map(q => new THREE.Vector2(q[0], q[1]))); (trous || []).forEach(h => S.holes.push(new THREE.Path(h.map(q => new THREE.Vector2(q[0], q[1]))))); const G = new THREE.ExtrudeGeometry(S, { depth: d1 - d0, bevelEnabled: false, steps: seg, curveSegments: 1 }).translate(0, 0, d0); return T.geo(G, M, t); };
  T.geo = (G0, M, t = 1) => { const G = G0.index ? G0.toNonIndexed() : G0, P = G.attributes.position, N = G.attributes.normal, U = G.attributes.uv, N3 = M ? new THREE.Matrix3().getNormalMatrix(M) : null; for (let i = 0; i < P.count; i++) { a.fromBufferAttribute(P, i); if (M) a.applyMatrix4(M); p.push(a.x, a.y, a.z); a.fromBufferAttribute(N, i); if (M) a.applyMatrix3(N3).normalize(); n.push(a.x, a.y, a.z); c.push(t, t, t); u.push(U ? U.getX(i) : 0, U ? U.getY(i) : 0); } G.dispose(); if (G !== G0) G0.dispose(); return T; };
  T.fut = (x, y0, y1, z, r0, r1 = r0, k = 8, t = 1) => T.geo(new THREE.CylinderGeometry(r1, r0, y1 - y0, k, 1, true).translate(x, (y0 + y1) / 2, z), null, t);
  T.pointe = (x, y0, y1, z, r, k = 4, t = 1) => T.geo(new THREE.ConeGeometry(r, y1 - y0, k, 1, true).rotateY(PI / k).translate(x, (y0 + y1) / 2, z), null, t);
  T.geometrie = () => { const G = new THREE.BufferGeometry(), f = (k, l, d) => G.setAttribute(k, new THREE.Float32BufferAttribute(l, d)); f('position', p, 3); f('normal', n, 3); f('color', c, 3); f('uv', u, 2); return G; };
  T.objet = (m, ombre = true) => { const o = new THREE.Mesh(T.geometrie(), m); o.castShadow = ombre; o.receiveShadow = ombre; return o; };
  return T;
}
/* outlines: a pointed arch (half-width a, foot y0, springing ys, rise h), a circle, a rectangle */
export function ogive(s, y0, ys, a, h, k = 6) { const r = (a * a + h * h) / (2 * a), m = asin(Math.min(1, h / r)), P = [[s - a, y0], [s + a, y0]]; for (let i = 0; i <= k; i++) { const t = m * i / k; P.push([s - (r - a) + r * cos(t), ys + r * sin(t)]); } for (let i = k - 1; i >= 0; i--) { const t = m * i / k; P.push([s + (r - a) - r * cos(t), ys + r * sin(t)]); } return P; }
export const cercle = (s, y, r, k = 24) => Array.from({ length: k }, (_, i) => [s + r * cos(i * 2 * PI / k), y + r * sin(i * 2 * PI / k)]);
export const rect = (s0, y0, s1, y1) => [[s0, y0], [s1, y0], [s1, y1], [s0, y1]];
/* the ring between two arches that stand on the same ground */
export const anneau = (g, p) => [...g.slice(1), g[0], ...[p[0], ...p.slice(1).reverse()]];
/* the same thing many times: l = [[x, y, z, turn, width, height, depth]…] */
export function pareils(G, m, l, ombre = true) { const o = new THREE.InstancedMesh(G, m, l.length), X = new THREE.Matrix4(), q = new THREE.Quaternion(); l.forEach(([x, y, z, a = 0, sx = 1, sy = sx, sz = sx], i) => { X.compose(V(x, y, z), q.setFromAxisAngle(Y, a), V(sx, sy, sz)); o.setMatrixAt(i, X); }); o.castShadow = ombre; o.receiveShadow = ombre; o.computeBoundingSphere(); return o; }

/* a post: four sides, no ends */
export const poteau = (l, h) => new THREE.CylinderGeometry(l * .7, l * .7, h, 4, 1, true).rotateY(PI / 4).translate(0, h / 2, 0);
