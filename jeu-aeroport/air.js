// L'aéroport, « Pourquoi un avion vole ? » : l'air autour d'une aile, sans dessin. Aucun dessin truqué : l'écoulement est calculé (un cercle transformé en aile par z = ζ + 1/ζ, Joukowski).
// C'est l'air SANS frottement (Euler). Avec le frottement, l'air finit par se décoller de l'aile : le décrochage vient de la courbe mesurée de physique.js, pas d'ici.
// Repère de l'écran : le vent arrive de gauche, à la vitesse 1 ; la corde de l'aile fait environ 4 ; y vers le haut.
import { cl } from './physique.js';
const mul = (a, b) => [a[0] * b[0] - a[1] * b[1], a[0] * b[1] + a[1] * b[0]], div = (a, b) => { const d = b[0] * b[0] + b[1] * b[1]; return [(a[0] * b[0] + a[1] * b[1]) / d, (a[1] * b[0] - a[0] * b[1]) / d]; };
const racine = z => { const r = Math.hypot(z[0], z[1]), x = Math.sqrt((r + z[0]) / 2), y = Math.sqrt(Math.max(0, (r - z[0]) / 2)); return [x, z[1] < 0 ? -y : y]; };
export const RAD = Math.PI / 180, RHO0 = 1.225, SURFACE = 13.6, MASSE = 1000, G = 9.81;
/** aile(angle en degrés, creux 0..1, épaisseur 0..1) : le contour et l'air autour */
export function aile(deg, creux = .5, epais = .5) {
  const a = deg * RAD, m = [-(.03 + .15 * epais), .22 * creux], R = Math.hypot(1 - m[0], m[1]), b = Math.asin(m[1] / R), gamma = 4 * Math.PI * R * Math.sin(a + b), va = [Math.cos(a), Math.sin(a)], vb = [va[0], -va[1]];
  const versEcran = z => mul(z, vb), versAile = z => mul(z, va), forme = q => { const i = div([1, 0], q); return [q[0] + i[0], q[1] + i[1]]; };
  /* le point du cercle qui donne ce point de l'air : la plus extérieure des deux solutions ; null dans l'aile */
  function source(X, Y) { const z = versAile([X, Y]), r = racine([z[0] * z[0] - z[1] * z[1] - 4, 2 * z[0] * z[1]]), p = [(z[0] + r[0]) / 2, (z[1] + r[1]) / 2], q = [(z[0] - r[0]) / 2, (z[1] - r[1]) / 2], dp = Math.hypot(p[0] - m[0], p[1] - m[1]), dq = Math.hypot(q[0] - m[0], q[1] - m[1]); return Math.max(dp, dq) < R * 1.0005 ? null : dp >= dq ? p : q; }
  /* la vitesse conjuguée dans le plan de l'aile, et la dérivée de la forme */
  function champ(q) { const d = [q[0] - m[0], q[1] - m[1]], d2 = mul(d, d), k = div([va[0] * R * R, va[1] * R * R], d2), g = div([0, gamma / 2 / Math.PI], d); const w = [vb[0] - k[0] + g[0], vb[1] - k[1] + g[1]], i = div([1, 0], mul(q, q)), f = [1 - i[0], -i[1]], n = f[0] * f[0] + f[1] * f[1]; if (n < 1e-5) return null; const c = div(w, f); return { v: [c[0], -c[1]], f }; }
  function vitesse(X, Y) { const q = source(X, Y); if (!q) return null; const c = champ(q); return c ? versEcran(c.v) : null; }
  /** un filet d'air : des points à intervalles de temps égaux */
  function filet(X, Y, dt = .04, n = 400, fin = 6) {
    let q = source(X, Y); const l = [[X, Y]]; if (!q) return l;
    const v = p => { const c = champ(p); if (!c) return [0, 0]; const d = div(c.v, c.f), h = Math.hypot(d[0], d[1]); return h > 6 ? [d[0] * 6 / h, d[1] * 6 / h] : d; };
    for (let i = 0; i < n; i++) { const k = v(q), p = [q[0] + k[0] * dt / 2, q[1] + k[1] * dt / 2], h = v(p); q = [q[0] + h[0] * dt, q[1] + h[1] * dt]; const d = [q[0] - m[0], q[1] - m[1]], r = Math.hypot(d[0], d[1]); if (r < R * 1.001) q = [m[0] + d[0] / r * R * 1.001, m[1] + d[1] / r * R * 1.001]; const z = versEcran(forme(q)); l.push(z); if (z[0] > fin) break; }
    return l;
  }
  const contour = []; for (let i = 0; i <= 120; i++) { const t = -b + i / 120 * 2 * Math.PI; contour.push(versEcran(forme([m[0] + R * Math.cos(t), m[1] + R * Math.sin(t)]))); }
  /** la pression, comparée à celle de l'air tranquille : 1 = tout l'élan de l'air arrêté, négatif = moins (Bernoulli) */
  const pression = (X, Y) => { const v = vitesse(X, Y); return v ? 1 - v[0] * v[0] - v[1] * v[1] : null; };
  /** ce que la pression pousse, additionnée tout autour de l'aile : [en travers, vers le haut] (½ρv² = 1) */
  function pousse(n = 4000) { let fx = 0, fy = 0; for (let i = 0; i < n; i++) { const t = -b + (i + .5) / n * 2 * Math.PI, q = [m[0] + R * Math.cos(t), m[1] + R * Math.sin(t)], c = champ(q); if (!c) continue; const cp = 1 - c.v[0] ** 2 - c.v[1] ** 2, tg = mul([-R * Math.sin(t), R * Math.cos(t)], c.f), d = versEcran([tg[0] * 2 * Math.PI / n, tg[1] * 2 * Math.PI / n]); fx -= cp * d[1]; fy += cp * d[0]; } return [fx, fy]; }
  return { a, gamma, contour, vitesse, pression, filet, pousse, avant: contour.reduce((p, q) => q[0] < p[0] ? q : p), arriere: contour[0] };
}
/** la densité de l'air selon la hauteur (atmosphère standard, en dessous de 11 km) */
export const rho = h => RHO0 * Math.pow(1 - 2.25577e-5 * h, 4.2559);
/** L = ½ ρ v² S C, en newtons ; v en m/s */
export const portance = (v, c, h = 0, s = SURFACE) => .5 * rho(h) * v * v * s * c;
export const C = deg => cl(deg * RAD);
/** la course : combien de temps, dessus et dessous, pour passer du bord d'attaque au bord de fuite */
export function course(w, dt = .02) {
  const l = []; for (let y = -1.6; y <= 1.6; y += .02) { const f = w.filet(-5, y, dt, 700, w.arriere[0]); if (f[f.length - 1][0] >= w.arriere[0]) { const f2 = f[f.length - 1]; l.push({ y, t: f.length * dt, f, dessus: f2[1] > w.arriere[1] }); } }
  const haut = l.filter(x => x.dessus), bas = l.filter(x => !x.dessus); return { dessus: haut[3], dessous: bas[bas.length - 4] };
}
