/* The ground of a city, without any drawing: heights, bridges, where one can walk, and the way from one place to another. Tested alone by outils/chemins.mjs.
 * lire(buffer) reads villes/ID.bin (see outils/fabriquer.py) ; Sol(v) answers: haut(x, z, y) the height under someone who stands at y ; case_(x, z): 0 wall, 1 on foot, 2 street, 3 grass, 4 water ; passe(x, z, y, x2, z2, r) can one step there (never onto a rock face: raide(x, z), nor up the abutment under a bridge) ; route(a, b) the way, as points. */
const { min, max, abs, floor, hypot, sin, PI } = Math;
export function lire(b) {
  const n = new DataView(b).getUint32(0, true), t = JSON.parse(new TextDecoder().decode(new Uint8Array(b, 4, n))), o = 4 + n; t.b = b; t.o = o;
  t.h = new Uint16Array(b, o + t.sol, t.nx * t.nz); t.g = new Uint8Array(b, o + t.grille, 4 * t.W * t.H); const l = (c, T, k) => { const a = new T(b, o + c[1], c[0] * k), r = []; for (let i = 0; i < c[0]; i++) r.push(Array.from(a.subarray(i * k, i * k + k), T === Int16Array ? x => x / 20 : x => x)); return r; };
  t.arbres = l(t.arbres, Int16Array, 4); t.lampes = l(t.lampes, Int16Array, 3); t.zebres = seuls(l(t.zebres, Float32Array, 5)); chaussee(t); return t;
}
// one crossing at a time: the map has one for each footpath, and several paths can cross the same street within a few metres. The one in the middle stays ; [x, z, a, l, y], a: the way of the street, 10 l: its width
export function seuls(Z) {
  const pres = (p, q) => { const x = q[0] - p[0], z = q[1] - p[1], c = Math.cos(p[2]), s = sin(p[2]); return p !== q && abs(Math.cos(p[2] - q[2])) > .85 && abs(x * c + z * s) < 10 && abs(z * c - x * s) < (p[3] + q[3]) * 5 - 1.5; };
  const reste = Z.slice(), n = new Map(Z.map(p => [p, Z.filter(q => pres(p, q))])), loin = p => n.get(p).reduce((d, q) => d + hypot(q[0] - p[0], q[1] - p[1]), 0), garde = new Set(); reste.sort((p, q) => n.get(q).length - n.get(p).length || loin(p) - loin(q)).forEach(p => { if (![...garde].some(q => pres(p, q))) garde.add(p); }); return Z.filter(p => garde.has(p));
}
// the squares of 1 m whose middle is nearer than R to the line a-b
function bande(v, a, b, R, f) { const { W, H } = v, ux = b[0] - a[0], uz = b[1] - a[1], n = ux * ux + uz * uz || 1; for (let z = max(-H, floor(min(a[1], b[1]) - R)); z < min(H, max(a[1], b[1]) + R); z++) for (let x = max(-W, floor(min(a[0], b[0]) - R)); x < min(W, max(a[0], b[0]) + R); x++) { const t = min(1, max(0, ((x + .5 - a[0]) * ux + (z + .5 - a[1]) * uz) / n)); if (hypot(x + .5 - a[0] - ux * t, z + .5 - a[1] - uz * t) < R) f((z + H) * 2 * W + x + W); } }
// where cars drive is a street, also where a footpath of the map was drawn over it ; zebre: the crossings, on the same squares
function chaussee(v) {
  // the edge of a street that hangs over a rock face (grass in the built file, steeper than stairs, beyond 0.4 of the width: outils/terrasses.py) stays grass: one walked from there down the face. Pavement still becomes roadway there: a leaning pavement is sometimes the only way on foot
  const { W, H, pas, nx, nz, h } = v, pentu = k => { const a = (k % (2 * W) + .5) / pas, b = (floor(k / (2 * W)) + .5) / pas, i = min(floor(a), nx - 2), j = min(floor(b), nz - 2), q = j * nx + i; return (a - i + b - j <= 1 ? hypot(h[q + 1] - h[q], h[q + nx] - h[q]) : hypot(h[q + nx + 1] - h[q + nx], h[q + nx + 1] - h[q + 1])) > .85 * pas * 50; };
  const g = v.g = v.g.slice(); v.rues.forEach(r => { for (let i = 1; i < r.p.length; i++) { bande(v, r.p[i - 1], r.p[i], r.l / 2, k => { if (g[k] === 1 || g[k] === 3 && !pentu(k)) g[k] = 2; }); bande(v, r.p[i - 1], r.p[i], r.l * .4, k => { if (g[k] === 3) g[k] = 2; }); } });
  // a crossing that ends in a wall or in the water leads nowhere: it is not painted
  { const { W, H } = v, L = 2 * W, k = (x, z) => { const c = floor(x + W), r = floor(z + H); return c < 0 || r < 0 || c >= L || r >= 2 * H ? 0 : g[r * L + c]; }; v.zebres = v.zebres.filter(([x, z, a, l]) => [-1, 1].every(s => [0, 1.5, -1.5].some(w => { for (let e = Math.max(1, l * 5 - 2.5); e < l * 5 + 8; e += .25) { const c = k(x - Math.sin(a) * s * e + Math.cos(a) * w, z + Math.cos(a) * s * e + Math.sin(a) * w); if (c !== 2) return c === 1 || c === 3; } return false; }))); }
  const q = v.passages = new Uint8Array(g.length); v.zebres.forEach(([x, z, a, l]) => { const n = [-sin(a) * (l * 5 + .6), Math.cos(a) * (l * 5 + .6)]; bande(v, [x - n[0], z - n[1]], [x + n[0], z + n[1]], 1.75, k => { q[k] = 1; }); });
  const c = (x, z) => g[floor(z + v.H) * 2 * v.W + floor(x + v.W)]; v.arbres = v.arbres.filter(a => c(a[0], a[1]) !== 2); v.lampes = v.lampes.filter(a => c(a[0], a[1]) !== 2);
}
export function Sol(v) {
  const { W, H, pas, nx, nz, h, g } = v, L = 2 * W;
  function terre(x, z) { const a = (x + W) / pas, b = (z + H) / pas, i = min(max(floor(a), 0), nx - 2), j = min(max(floor(b), 0), nz - 2), u = a - i, w = b - j, k = j * nx + i, A = h[k], B = h[k + 1], C = h[k + nx], E = h[k + nx + 1]; return (u + w <= 1 ? A + (B - A) * u + (C - A) * w : E + (C - E) * (1 - u) + (B - E) * (1 - w)) / 50; }
  // a rock face: the ground there climbs steeper than stairs (RAIDE, 40°). Nobody steps onto it, except on a street (the map may draw one wider than its terrace) ; whoever is on it can only come down. Flat cities have none: they are not even asked
  const RAIDE = .85; let relief = false; for (let k = 0; k < h.length - nx && !relief; k++) if (abs(h[k] - h[k + nx]) > RAIDE * pas * 50 || (k + 1) % nx && abs(h[k] - h[k + 1]) > RAIDE * pas * 50) relief = true;
  function raide(x, z) { if (!relief) return false; const a = (x + W) / pas, b = (z + H) / pas, i = min(max(floor(a), 0), nx - 2), j = min(max(floor(b), 0), nz - 2), k = j * nx + i, A = h[k], B = h[k + 1], C = h[k + nx], E = h[k + nx + 1]; return (a - i + b - j <= 1 ? hypot(B - A, C - A) : hypot(E - C, E - B)) > RAIDE * pas * 50; }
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
  // what stands there and has a width: trunks, posts, benches. As wide as it is drawn, no more
  const solides = new Map(), carre = (x, z) => floor(x / 4) * 4096 + floor(z / 4); let seuils = []; function solide(x, z, r) { if (seuils.some(q => hypot(q[0] - x, q[1] - z) < 1.9 + r)) return; const k = carre(x, z); if (!solides.has(k)) solides.set(k, []); solides.get(k).push([x, z, r]); }
  v.arbres.forEach(a => solide(a[0], a[1], a[3] * .026)); v.lampes.forEach(a => solide(a[0], a[1], .09));
  function degager(l) { seuils = l; solides.forEach((q, k) => solides.set(k, q.filter(o => !l.some(p => hypot(p[0] - o[0], p[1] - o[1]) < 1.9 + o[2])))); }      // nothing bars a door
  function contre(x, z, X, Z, r) { const i0 = floor(X / 4), j0 = floor(Z / 4), sur0 = x === X && z === Z; for (let i = -1; i < 2; i++) for (let j = -1; j < 2; j++) { const l = solides.get((i0 + i) * 4096 + j0 + j); if (l) for (const q of l) { const d = hypot(q[0] - X, q[1] - Z); if (d < q[2] + r && (sur0 || d < hypot(q[0] - x, q[1] - z))) return true; } } return false; }      // one can always step away
  // the edge of a quay or of a bridge: on the squares near water or near a deck, nobody comes nearer than BORD to the drop
  const BORD = .75, pres = new Uint8Array(L * 2 * H); for (let r = 1; r < 2 * H - 1; r++) for (let c = 1; c < L - 1; c++) if (g[r * L + c] === 4) for (let i = -1; i < 2; i++) for (let j = -1; j < 2; j++) pres[(r + i) * L + c + j] = 1;
  v.ponts.forEach(p => { for (let i = 0; i < p.p.length; i++) bande(v, p.p[i], p.p[(i + 1) % p.p.length], 2, k => { pres[k] = 1; }); });
  const eau = (x, z) => v.niveau !== null && (case_(x, z) === 4 || terre(x, z) < v.niveau + .15);      // in Luxembourg the river is level with its banks: the squares are enough
  function bord(x, z, y) { const c = floor(x + W), r = floor(z + H); if (c < 0 || r < 0 || c >= L || r >= 2 * H || !pres[r * L + c]) return false; if (y === undefined) y = haut(x, z); const pont = sur(x, z, y); for (let i = 0; i < 8; i++) { const X = x + BORD * sin(i * PI / 4), Z = z + BORD * sin(i * PI / 4 + PI / 2); if (sur(X, Z, y)) continue; if (eau(X, Z) || pont && haut(X, Z, y) < y - 1.2) return true; } return false; }
  const zebre = (x, z) => { const c = floor(x + W), r = floor(z + H); return c >= 0 && r >= 0 && c < L && r < 2 * H && v.passages[r * L + c] === 1; };
  const danger = (x, z) => case_(x, z) === 2 && !zebre(x, z);      // on the roadway, outside a crossing
  const sousTablier = (x, z) => { const t = terre(x, z) + 2.2; for (const p of v.ponts) if (tablier(p, x, z) > t && (dedans(p, x, z) || dedans(p, x + .7, z) || dedans(p, x - .7, z) || dedans(p, x, z + .7) || dedans(p, x, z - .7))) return true; return false; };      // the squares of a deck reach a little beyond its outline
  function passe(x, z, y, x2, z2, r = .35, pente = 1.5) {
    if (v.gene && v.gene(x2, z2, min(r, .8))) return false;      // a parked car
    if (!(ouvert(x2 + r, z2) && ouvert(x2 - r, z2) && ouvert(x2, z2 + r) && ouvert(x2, z2 - r))) return false;
    if (contre(x, z, x2, z2, min(r, .6) - .05)) return false;
    if (relief && raide(x2, z2) && (case_(x2, z2) !== 2 || sousTablier(x2, z2)) && abs(haut(x2, z2, y) - terre(x2, z2)) < .2 && !(raide(x, z) && terre(x2, z2) <= terre(x, z))) return false;      // under a deck, the roadway square is the deck's: the face below it is the abutment, nobody climbs it
    const d = hypot(x2 - x, z2 - z) || 1e-6, u = (x2 - x) / d, w = (z2 - z) / d, e = max(d, 1.2), y2 = haut(x + u * e, z + w * e, y); if (y === undefined) y = haut(x, z); if (abs(y2 - y) > pente * e + (case_(x2, z2) === 2 ? 1 : .25)) return false;
    return !bord(x2, z2, haut(x2, z2, y)) || d > 1e-5 && bord(x, z, y);
  }
  // the way from a to b on cells of 2 m (A*): a list of [x, z], straightened ; null if there is none within « assez » cells. On foot (marge up to 1), the pavement and the crossings: a metre on the roadway counts for five. In a car, the other way round
  function route(a, b, assez = 260000, marge = .8) {
    const pied = marge <= 1, prix = (x, z) => pied ? danger(x, z) ? 5 : 1 : case_(x, z) === 2 ? 1 : 2.5;
    const P = 2, w = floor(2 * W / P), hh = floor(2 * H / P), N = w * hh, ci = (x, z) => min(max(floor((z + H) / P), 0), hh - 1) * w + min(max(floor((x + W) / P), 0), w - 1), X = i => (i % w + .5) * P - W, Z = i => (floor(i / w) + .5) * P - H, D = ci(a[0], a[1]), B = ci(b[0], b[1]);
    const cout = new Float32Array(N).fill(1e9), dou = new Int32Array(N).fill(-1), y = new Float32Array(N), tas = [], met = (i, f) => { let k = tas.length; tas.push([f, i]); while (k) { const p = k - 1 >> 1; if (tas[p][0] <= tas[k][0]) break; [tas[p], tas[k]] = [tas[k], tas[p]]; k = p; } }, prend = () => { const r = tas[0], q = tas.pop(); if (tas.length) { tas[0] = q; let k = 0; for (;;) { let m = k; for (const s of [2 * k + 1, 2 * k + 2]) if (s < tas.length && tas[s][0] < tas[m][0]) m = s; if (m === k) break; [tas[m], tas[k]] = [tas[k], tas[m]]; k = m; } } return r; };
    const est = i => hypot(X(i) - b[0], Z(i) - b[1]); cout[D] = 0; y[D] = a[2] === undefined ? haut(a[0], a[1]) : a[2]; met(D, est(D)); let fin = -1, vu = 0, pres = D, dp = est(D); const clos = new Uint8Array(N);
    while (tas.length && vu++ < assez) { const i = prend()[1]; if (clos[i]) continue; clos[i] = 1; const e = est(i); if (e < dp) { dp = e; pres = i; } if (i === B || e < 1.5) { fin = i; break; }
      const cx = i % w, cz = floor(i / w), x = X(i), z = Z(i); for (let dz = -1; dz < 2; dz++) for (let dx = -1; dx < 2; dx++) { if (!dx && !dz) continue; const q = cx + dx, s = cz + dz; if (q < 0 || s < 0 || q >= w || s >= hh) continue; const k = s * w + q; if (clos[k]) continue; const xk = X(k), zk = Z(k);
        if (!passe(x, z, y[i], (x + xk) / 2, (z + zk) / 2, .5, 1.1) || !passe((x + xk) / 2, (z + zk) / 2, haut((x + xk) / 2, (z + zk) / 2, y[i]), xk, zk, marge, 1.1)) continue;
        const yk = haut(xk, zk, y[i]), c = cout[i] + hypot(dx, dz) * P * (prix(xk, zk) + prix((x + xk) / 2, (z + zk) / 2)) / 2 + abs(yk - y[i]) * 1.5; if (c < cout[k]) { cout[k] = c; dou[k] = i; y[k] = yk; met(k, c + est(k) * 1.5);      /* straight on first: twice as fast, the way is one percent longer */ } } }
    if (fin < 0) { if (dp > 14) return null; fin = pres; } const l = []; for (let i = fin; i >= 0; i = dou[i]) l.push([X(i), Z(i), y[i]]); l.reverse(); l[0] = [a[0], a[1], y[D]];
    // straight lines where nothing is in the way
    const expose = new Float32Array(l.length); for (let k = 1; k < l.length; k++) expose[k] = expose[k - 1] + ((prix(l[k][0], l[k][1]) + prix((l[k][0] + l[k - 1][0]) / 2, (l[k][1] + l[k - 1][1]) / 2)) / 2 - 1) * hypot(l[k][0] - l[k - 1][0], l[k][1] - l[k - 1][1]);
    const r = [l[0]]; let i = 0; while (i < l.length - 1) { let j = min(l.length - 1, i + 16); for (; j > i + 1; j--) { let [x, z, y0] = l[i]; const [x2, z2] = l[j], n = Math.ceil(hypot(x2 - x, z2 - z)); let bon = true, ex = 0; const libre = expose[j] - expose[i] + 1.5, pasK = hypot(x2 - x, z2 - z) / (n || 1); for (let k = 1; k <= n && bon; k++) { const xx = l[i][0] + (x2 - l[i][0]) * k / n, zz = l[i][1] + (z2 - l[i][1]) * k / n; if ((ex += (prix(xx, zz) - 1) * pasK) > libre || !passe(x, z, y0, xx, zz, .6)) bon = false; else { y0 = haut(xx, zz, y0); x = xx; z = zz; } } if (bon && abs(y0 - l[j][2]) < 1) break; } r.push(l[j]); i = j; } return r;
  }
  const longueur = l => { let s = 0; for (let i = 1; i < l.length; i++) s += hypot(l[i][0] - l[i - 1][0], l[i][1] - l[i - 1][1]); return s; };
  return { terre, haut, raide, case_, masque, ouvert, passe, route, sur, longueur, zebre, danger, bord, solide, contre, degager, tablier };
}
