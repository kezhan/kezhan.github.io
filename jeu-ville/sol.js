/* The ground of a city, without any drawing: heights, bridges, where one can walk, and the way from one place to another. Tested alone by outils/chemins.mjs.
 * lire(buffer) reads villes/ID.bin (see outils/fabriquer.py) ; Sol(v) answers: haut(x, z, y) the height under someone who stands at y ; case_(x, z): 0 wall, 1 on foot, 2 street, 3 grass, 4 water ; passe(x, z, y, x2, z2, r) can one step there ; route(a, b) the way, as points. */
const { min, max, abs, floor, hypot, sin, PI } = Math;
export function lire(b) {
  const n = new DataView(b).getUint32(0, true), t = JSON.parse(new TextDecoder().decode(new Uint8Array(b, 4, n))), o = 4 + n; t.b = b; t.o = o;
  t.h = new Uint16Array(b, o + t.sol, t.nx * t.nz); t.g = new Uint8Array(b, o + t.grille, 4 * t.W * t.H); const l = (c, T, k) => { const a = new T(b, o + c[1], c[0] * k), r = []; for (let i = 0; i < c[0]; i++) r.push(Array.from(a.subarray(i * k, i * k + k), T === Int16Array ? x => x / 20 : x => x)); return r; };
  t.arbres = l(t.arbres, Int16Array, 4); t.lampes = l(t.lampes, Int16Array, 3); t.zebres = l(t.zebres, Float32Array, 5); return t;
}
export function Sol(v) {
  const { W, H, pas, nx, nz, h, g } = v, L = 2 * W;
  function terre(x, z) { const a = (x + W) / pas, b = (z + H) / pas, i = min(max(floor(a), 0), nx - 2), j = min(max(floor(b), 0), nz - 2), u = a - i, w = b - j, k = j * nx + i, A = h[k], B = h[k + 1], C = h[k + nx], E = h[k + nx + 1]; return (u + w <= 1 ? A + (B - A) * u + (C - A) * w : E + (C - E) * (1 - u) + (B - E) * (1 - w)) / 50; }
  const case_ = (x, z) => { const c = floor(x + W), r = floor(z + H); return c < 0 || r < 0 || c >= L || r >= 2 * H ? 0 : g[r * L + c]; };
  v.ponts.forEach(p => { const X = p.p.map(q => q[0]), Z = p.p.map(q => q[1]); p.bb = [min(...X), min(...Z), max(...X), max(...Z)]; });
  const dedans = (p, x, z) => { if (x < p.bb[0] || z < p.bb[1] || x > p.bb[2] || z > p.bb[3]) return false; let r = false; for (let i = 0, l = p.p, j = l.length - 1; i < l.length; j = i++) if (l[i][1] > z !== l[j][1] > z && x < (l[j][0] - l[i][0]) * (z - l[i][1]) / (l[j][1] - l[i][1]) + l[i][0]) r = !r; return r; };
  const tablier = (p, x, z) => { const s = min(1, max(0, ((x - p.a[0]) * p.u[0] + (z - p.a[1]) * p.u[1]) / p.l)); return p.y[0] + (p.y[1] - p.y[0]) * s + p.c * sin(PI * s); };
  // on a bridge or under it: the surface nearest to where one already is. The map cuts one bridge into pieces that overlap, a little higher or lower: nobody stands between two surfaces less than 2.2 m apart, so one goes up to the top one
  function haut(x, z, y) {
    const t = terre(x, z); let r = t, l = null; for (const p of v.ponts) if (dedans(p, x, z)) { const d = tablier(p, x, z) + .04; (l = l || [t]).push(d); if (y === undefined ? d > r : abs(d - y) < abs(r - y) || y > d) r = d; }
    if (l) for (let i = 0; i < l.length; i++) if (l[i] > r && l[i] < r + 2.2) { r = l[i]; i = -1; } return r;
  }
  const sur = (x, z, y) => { for (const p of v.ponts) if (dedans(p, x, z) && abs(tablier(p, x, z) - y) < 1.4) return p; return null; };
  // is there a building between two places ? (two lines, so that a corner does not hide somebody by half)
  const masque = (x, z, X, Z) => { const d = hypot(X - x, Z - z) || 1, u = (X - x) / d, w = (Z - z) / d; for (const k of [-.7, .7]) { let mur = 0; for (let s = 2; s < d - .5 && mur < 2; s += 1) mur = case_(x + u * s - w * k * s / d, z + w * s + u * k * s / d) ? 0 : mur + 1; if (mur < 2) return false; } return true; };
  const ouvert = (x, z) => { const c = case_(x, z); return c > 0 && c < 4; };
  function passe(x, z, y, x2, z2, r = .35, pente = 1.5) {
    if (v.gene && v.gene(x2, z2, min(r, .8))) return false;      // a parked car
    if (!(ouvert(x2 + r, z2) && ouvert(x2 - r, z2) && ouvert(x2, z2 + r) && ouvert(x2, z2 - r))) return false;
    const d = hypot(x2 - x, z2 - z) || 1e-6, u = (x2 - x) / d, w = (z2 - z) / d, e = max(d, 1.2), y2 = haut(x + u * e, z + w * e, y); if (y === undefined) y = haut(x, z); return abs(y2 - y) <= pente * e + (case_(x2, z2) === 2 ? 1 : .25);
  }
  // the way from a to b on cells of 2 m (A*): a list of [x, z], straightened ; null if there is none within « assez » cells
  function route(a, b, assez = 260000, marge = .8) {
    const P = 2, w = floor(2 * W / P), hh = floor(2 * H / P), N = w * hh, ci = (x, z) => min(max(floor((z + H) / P), 0), hh - 1) * w + min(max(floor((x + W) / P), 0), w - 1), X = i => (i % w + .5) * P - W, Z = i => (floor(i / w) + .5) * P - H, D = ci(a[0], a[1]), B = ci(b[0], b[1]);
    const cout = new Float32Array(N).fill(1e9), dou = new Int32Array(N).fill(-1), y = new Float32Array(N), tas = [], met = (i, f) => { let k = tas.length; tas.push([f, i]); while (k) { const p = k - 1 >> 1; if (tas[p][0] <= tas[k][0]) break; [tas[p], tas[k]] = [tas[k], tas[p]]; k = p; } }, prend = () => { const r = tas[0], q = tas.pop(); if (tas.length) { tas[0] = q; let k = 0; for (;;) { let m = k; for (const s of [2 * k + 1, 2 * k + 2]) if (s < tas.length && tas[s][0] < tas[m][0]) m = s; if (m === k) break; [tas[m], tas[k]] = [tas[k], tas[m]]; k = m; } } return r; };
    const est = i => hypot(X(i) - b[0], Z(i) - b[1]); cout[D] = 0; y[D] = a[2] === undefined ? haut(a[0], a[1]) : a[2]; met(D, est(D)); let fin = -1, vu = 0, pres = D, dp = est(D); const clos = new Uint8Array(N);
    while (tas.length && vu++ < assez) { const i = prend()[1]; if (clos[i]) continue; clos[i] = 1; const e = est(i); if (e < dp) { dp = e; pres = i; } if (i === B || e < 1.5) { fin = i; break; }
      const cx = i % w, cz = floor(i / w), x = X(i), z = Z(i); for (let dz = -1; dz < 2; dz++) for (let dx = -1; dx < 2; dx++) { if (!dx && !dz) continue; const q = cx + dx, s = cz + dz; if (q < 0 || s < 0 || q >= w || s >= hh) continue; const k = s * w + q; if (clos[k]) continue; const xk = X(k), zk = Z(k);
        if (!passe(x, z, y[i], (x + xk) / 2, (z + zk) / 2, .5, 1.1) || !passe((x + xk) / 2, (z + zk) / 2, haut((x + xk) / 2, (z + zk) / 2, y[i]), xk, zk, marge, 1.1)) continue;
        const yk = haut(xk, zk, y[i]), c = cout[i] + hypot(dx, dz) * P * (case_(xk, zk) === 2 ? 1.25 : 1) + abs(yk - y[i]) * 1.5; if (c < cout[k]) { cout[k] = c; dou[k] = i; y[k] = yk; met(k, c + est(k)); } } }
    if (fin < 0) { if (dp > 14) return null; fin = pres; } const l = []; for (let i = fin; i >= 0; i = dou[i]) l.push([X(i), Z(i), y[i]]); l.reverse(); l[0] = [a[0], a[1], y[D]];
    // straight lines where nothing is in the way
    const r = [l[0]]; let i = 0; while (i < l.length - 1) { let j = min(l.length - 1, i + 16); for (; j > i + 1; j--) { let [x, z, y0] = l[i]; const [x2, z2] = l[j], n = Math.ceil(hypot(x2 - x, z2 - z)); let bon = true; for (let k = 1; k <= n && bon; k++) { const xx = l[i][0] + (x2 - l[i][0]) * k / n, zz = l[i][1] + (z2 - l[i][1]) * k / n; if (!passe(x, z, y0, xx, zz, .6)) bon = false; else { y0 = haut(xx, zz, y0); x = xx; z = zz; } } if (bon && abs(y0 - l[j][2]) < 1) break; } r.push(l[j]); i = j; } return r;
  }
  const longueur = l => { let s = 0; for (let i = 1; i < l.length; i++) s += hypot(l[i][0] - l[i - 1][0], l[i][1] - l[i - 1][1]); return s; };
  return { terre, haut, case_, masque, ouvert, passe, route, sur, longueur };
}
