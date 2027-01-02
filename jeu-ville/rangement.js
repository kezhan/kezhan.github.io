/* Where the furniture of the room stands, and whether it really fits. No drawing here: only lengths, so that a robot can check it without a screen.
 * The room is drawn twice as large as on its plan, so that one can walk in it: ECH units of the 3D room are one metre of the plan. Every length said to the child is a length of the plan.
 * A plan: { W half width, L length, xF middle of the window, m: { id: [x, z, k] } } ; x from -W to W, z from 0 (the door) to -L (the window) ; k quarter turns.
 * MEUBLES: id → { nom, le: its name inside a sentence, b: [x0, z0, x1, z1] its box when k is 0, f: [nx, nz] the side one uses it from, haut: it would hide a window, libre: one walks on it }.
 * boite(plan, id) → its box in the room ; souci(plan, id) → null when the piece may stand there, or { r: 'mur' | 'meuble' | 'porte' | 'fenetre' | 'lumiere' | 'passage', avec } ;
 * acces(plan) → the ids nobody can reach any more ; points(plan) → where one stands to use each thing ; chemin(plan, a, b) → the way round the furniture ;
 * jouer(plan) → the largest free rectangle of whole squares of the floor, the place to play: { b: its box, a, c: squares across and along, n: squares } ;
 * defaut(W, L, xF) → a plan where everything fits ; mesures(plan) → areas in m² ; manque(plan, id) → how many centimetres are missing, and in which direction ; cm(u), dit(u) → a length of the plan. */
export const ECH = 2, PAS = .1, RAYON = .35;
export const MEUBLES = {
  lit: { nom: 'Le lit', le: 'le lit', b: [-.8, -1.4, .8, 1.4], f: [-1, 0] },
  bureau: { nom: 'Le bureau', le: 'le bureau', b: [-.5, -1.1, .9, 1.1], f: [1, 0] },
  armoire: { nom: 'L’armoire', le: 'l’armoire', b: [-1, -.4, 1, .5], f: [0, 1], haut: true },
  etagere: { nom: 'L’étagère', le: 'l’étagère', b: [-1.2, -.25, 1.2, .25], f: [0, 1], haut: true },
  coin: { nom: 'Les jouets', le: 'les jouets', b: [-.5, -.5, .5, .5] },
  tapis: { nom: 'Le tapis', le: 'le tapis', b: [-1.5, -1.5, 1.5, 1.5], libre: true }
};
export const ORDRE = ['lit', 'bureau', 'armoire', 'etagere', 'coin', 'tapis'];
const { min, max, abs, round, floor, hypot } = Math, arr = v => round(v / PAS) / (1 / PAS);
export const tourner = (x, z, k) => (k &= 3) === 1 ? [z, -x] : k === 2 ? [-x, -z] : k === 3 ? [-z, x] : [x, z];
export function boite(plan, id, p = plan.m[id]) { const [a, b, c, d] = MEUBLES[id].b, [x0, z0] = tourner(a, b, p[2]), [x1, z1] = tourner(c, d, p[2]); return [p[0] + min(x0, x1), p[1] + min(z0, z1), p[0] + max(x0, x1), p[1] + max(z0, z1)]; }
const croise = (a, b, e = .001) => a[0] < b[2] - e && a[2] > b[0] + e && a[1] < b[3] - e && a[3] > b[1] + e;
// the strips that stay free: in front of the door, and a way to the window and its plants
export const porte = () => [-.9, -3.5, .9, 0], fenetre = (plan, large) => [plan.xF - (large ? 1 : .6), -plan.L, plan.xF + (large ? 1 : .6), -plan.L + 1.7];
export const xPlan = plan => min(2.6, plan.W - .8);      // the plan of the room hangs on the wall of the door, on the right
const durs = (plan, sauf) => ORDRE.filter(i => i !== sauf && plan.m[i] && !MEUBLES[i].libre);
function geometrie(plan, id) {
  const B = boite(plan, id), { W, L } = plan, e = .001; if (B[0] < -W - e || B[2] > W + e || B[1] < -L - e || B[3] > e) return { r: 'mur' };
  if (MEUBLES[id].libre) return null; if (croise(B, porte())) return { r: 'porte' }; if (MEUBLES[id].haut && croise(B, fenetre(plan, true))) return { r: 'lumiere' }; if (croise(B, fenetre(plan))) return { r: 'fenetre' };
  for (const i of durs(plan, id)) if (croise(B, boite(plan, i))) return { r: 'meuble', avec: i }; return null;
}
// where the feet may be: a grid of 20 cm of the room, with the width of a child around
function grille(plan) {
  const { W, L } = plan, c = .2, nx = round(2 * W / c) + 1, nz = round(L / c) + 1, B = durs(plan).map(i => boite(plan, i)), r = RAYON - .001, g = new Uint8Array(nx * nz);
  for (let j = 0; j < nz; j++) for (let i = 0; i < nx; i++) { const x = -W + i * c, z = -j * c; g[j * nx + i] = abs(x) < W - r && z < -.15 - r && z > -L + r && B.every(([a, d, e, f]) => x < a - r || x > e + r || z < d - r || z > f + r) ? 1 : 0; }
  return { g, nx, nz, c, k: (x, z) => { const i = round((x + W) / c), j = round(-z / c); return i < 0 || j < 0 || i >= nx || j >= nz ? -1 : j * nx + i; }, xz: k => [-W + k % nx * c, -floor(k / nx) * c] };
}
export const libre = (plan, x, z, r = RAYON) => abs(x) < plan.W - r && z < -.15 - r && z > -plan.L + r && durs(plan).every(i => { const [a, d, e, f] = boite(plan, i); return x < a - r || x > e + r || z < d - r || z > f + r; });
function parcours(G, de) { const d = new Int32Array(G.g.length).fill(-1), q = [de]; if (de < 0 || !G.g[de]) return d; d[de] = de; for (let n = 0; n < q.length; n++) { const k = q[n], i = k % G.nx; for (const v of [k - 1, k + 1, k - G.nx, k + G.nx]) if (v >= 0 && v < d.length && G.g[v] && d[v] < 0 && abs(v % G.nx - i) < 2) { d[v] = k; q.push(v); } } return d; }
// where one stands to use each thing ; the plan of the room hangs by the door, the window is where it is
export function points(plan) {
  const l = [{ id: 'fenetre', x: plan.xF, z: -plan.L + 1.35, c: [plan.xF, -plan.L] }, { id: 'plan', x: xPlan(plan) - .3, z: -1.1, c: [xPlan(plan), -.05] }];
  for (const id of ORDRE) { const M = MEUBLES[id], p = plan.m[id]; if (!M.f || !p) continue; const B = boite(plan, id), [nx, nz] = tourner(M.f[0], M.f[1], p[2]), cx = (B[0] + B[2]) / 2, cz = (B[1] + B[3]) / 2; l.push({ id, x: cx + nx * ((B[2] - B[0]) / 2 + .55), z: cz + nz * ((B[3] - B[1]) / 2 + .55), c: [cx, cz] }); }
  return l;
}
export function acces(plan) { const G = grille(plan), d = parcours(G, G.k(0, -1)); return points(plan).filter(p => { const k = G.k(p.x, p.z); return k < 0 || d[k] < 0; }).map(p => p.id); }
export function souci(plan, id) { const g = geometrie(plan, id); if (g) return g; if (MEUBLES[id].libre) return null; const a = acces(plan); return a.length ? { r: 'passage', avec: a[0] } : null; }
export const bon = plan => ORDRE.every(i => !plan.m[i] || !geometrie(plan, i)) && !acces(plan).length;
// the way from a to b round the furniture: the corners only
export function chemin(plan, a, b) {
  const G = grille(plan), pres = (x, z) => { let k = G.k(x, z); if (k >= 0 && G.g[k]) return k; let m = 1e9; k = -1; for (let i = 0; i < G.g.length; i++) if (G.g[i]) { const [X, Z] = G.xz(i), d = hypot(X - x, Z - z); if (d < m) { m = d; k = i; } } return k; }, de = pres(a[0], a[1]), vers = pres(b[0], b[1]); if (de < 0 || vers < 0) return [];
  const d = parcours(G, vers); if (d[de] < 0) return []; const l = []; for (let k = de; k !== vers; k = d[k]) l.push(G.xz(k)); l.push(b);
  const voit = (p, q) => { const n = Math.ceil(hypot(q[0] - p[0], q[1] - p[1]) / .1); for (let i = 1; i < n; i++) if (!libre(plan, p[0] + (q[0] - p[0]) * i / n, p[1] + (q[1] - p[1]) * i / n, RAYON + .02)) return false; return true; }, r = []; let p = a, i = 0;
  while (i < l.length - 1) { let j = l.length - 1; while (j > i && !voit(p, l[j])) j--; if (j <= i) j = i + 1; if (j < l.length - 1) r.push(l[j]); p = l[j]; i = j; } return r;
}
// a piece put where it was asked, the nearest place that is a multiple of 5 cm, pressed against a wall when it is a hand away
export function poser(plan, id, x, z, k) {
  const q = [arr(x), arr(z), k & 3], B = boite(plan, id, q), { W, L } = plan, a = .3;
  if (B[0] < -W + a) q[0] += -W - B[0]; else if (B[2] > W - a) q[0] += W - B[2]; if (B[1] < -L + a) q[1] += -L - B[1]; else if (B[3] > -a) q[1] += -B[3]; q[0] = round(q[0] * 100) / 100; q[1] = round(q[1] * 100) / 100; return q;
}
// everything along the walls, the way a room is usually furnished ; tried one after the other until each piece fits
export function defaut(W, L, xF = .85) {
  const plan = { W, L, xF, m: {} }, essais = {
    armoire: [[W - 1, -L + .4, 0], [-W + 1, -L + .4, 0], [W - .4, -L + 2.9, 3], [-W + .4, -L + 2.9, 1], [W - .4, -1.2, 3], [-W + .4, -1.2, 1]],
    etagere: [[-W + 1.2, -L + .25, 0], [W - 1.2, -L + .25, 0], [-W + .25, -L + 3, 1], [W - .25, -L + 3, 3], [-W + .25, -1.5, 1], [W - .25, -1.5, 3]],
    lit: [[W - .8, -L / 2 - .3, 0], [-W + .8, -L / 2 - .3, 2], [W - .8, -1.6, 0], [-W + .8, -1.6, 2]],
    bureau: [[-W + .5, -L / 2 + .4, 0], [W - .5, -L / 2 + .4, 2], [-W + .5, -1.3, 0], [W - .5, -1.3, 2], [-W + .5, -L + 2.6, 0]],
    coin: [[-.7, -L + .6, 0], [-1.2, -L + 1, 0], [W - .6, -.7, 0], [-W + .6, -.7, 0], [-1.6, -L / 2, 0]]
  };
  // in a small room the usual places may be taken: then along each wall, step by step, and at last anywhere
  const murs = id => { const l = []; for (let k = 0; k < 4; k++) for (let t = 0; t <= 1.001; t += .05) l.push([-W, -L * t, k], [W, -L * t, k], [(t * 2 - 1) * W, -L, k], [(t * 2 - 1) * W, 0, k]); for (let x = -W + .5; x < W; x += .5) for (let z = -.5; z > -L; z -= .5) l.push([x, z, 0]); return l; };
  for (const id of ['armoire', 'etagere', 'lit', 'bureau', 'coin']) { for (const e of [...essais[id], ...murs(id)]) { plan.m[id] = poser(plan, id, ...e); if (!geometrie(plan, id) && !acces(plan).length) break; delete plan.m[id]; } if (!plan.m[id]) return null; }
  plan.m.tapis = [0, arr(-L / 2 + .2), 0]; return plan;
}
// a kept arrangement, read again: what does not fit any more (another room, an old version) gives way to the usual one
export function relire(W, L, xF, m) { const d = defaut(W, L, xF); if (!m || typeof m !== 'object') return d; const plan = { W, L, xF, m: {} }; for (const id of ORDRE) { const p = m[id]; if (!Array.isArray(p) || !p.slice(0, 3).every(isFinite)) return d; plan.m[id] = [round(p[0] * 100) / 100, round(p[1] * 100) / 100, p[2] & 3]; } return bon(plan) ? plan : d; }
export const cm = u => round(u / ECH * 100), cote = (plan, id) => { const B = boite(plan, id); return [B[2] - B[0], B[3] - B[1]]; };
export const dit = u => { const c = cm(u); return c < 100 ? '{n} cm'.replace('{n}', c) : c % 100 ? '{a} m {n} cm'.replace('{a}', floor(c / 100)).replace('{n}', c % 100) : '{n} m'.replace('{n}', c / 100); };
// the areas, in square metres of the plan: the room, what stands on its floor, what is left to play
export function mesures(plan) { const m2 = u2 => round(u2 / ECH / ECH * 100) / 100, piece = m2(2 * plan.W * plan.L), pris = m2(durs(plan).reduce((s, i) => { const [w, d] = cote(plan, i); return s + w * d; }, 0)); return { piece, pris, reste: round((piece - pris) * 100) / 100, pour100: round(pris / piece * 100) }; }
// the piece does not pass: between what stands on its left and on its right (or before and behind), how much room is there, and how much is missing ?
export function manque(plan, id) {
  const B = boite(plan, id), { W, L } = plan, cx = (B[0] + B[2]) / 2, cz = (B[1] + B[3]) / 2, O = durs(plan, id).map(i => boite(plan, i)); let g = -W, d = W, h = -L, b = 0;
  for (const o of O) { if (o[1] < B[3] - .001 && o[3] > B[1] + .001) { if ((o[0] + o[2]) / 2 < cx) g = max(g, o[2]); else d = min(d, o[0]); } if (o[0] < B[2] - .001 && o[2] > B[0] + .001) { if ((o[1] + o[3]) / 2 < cz) h = max(h, o[3]); else b = min(b, o[1]); } }
  const lx = B[2] - B[0], lz = B[3] - B[1]; if (min(d - g, b - h) < .4) return null;      /* put right on top of another piece: there is no gap to speak of */ if (d - g < lx - .001 && (d - g) / lx <= (b - h) / lz) return { sens: 'x', place: d - g, piece: lx, manque: lx - (d - g) }; if (b - h < lz - .001) return { sens: 'z', place: b - h, piece: lz, manque: lz - (b - h) }; return null;
}
// the place to play: the largest rectangle made of whole squares of the floor (one square: one unit, 50 cm of the plan) where no piece of furniture stands
export function jouer(plan) {
  const nx = floor(2 * plan.W + .001), nz = floor(plan.L + .001), B = durs(plan).map(i => boite(plan, i)), pris = (i, j) => { const c = [-plan.W + i, -j - 1, -plan.W + i + 1, -j]; return B.some(o => croise(c, o)); }, h = new Array(nx).fill(0); let m = { n: 0, a: 0, c: 0, b: [0, 0, 0, 0] };
  for (let j = 0; j < nz; j++) { for (let i = 0; i < nx; i++) h[i] = pris(i, j) ? 0 : h[i] + 1; for (let i = 0; i < nx; i++) { let k = h[i]; for (let e = i; e < nx && k; e++) { k = min(k, h[e]); const n = k * (e - i + 1); if (n > m.n) m = { n, a: e - i + 1, c: k, b: [-plan.W + i, -j - 1, -plan.W + e + 1, -j - 1 + k] }; } } }
  return m;
}
