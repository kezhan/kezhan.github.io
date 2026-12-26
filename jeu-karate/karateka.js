/* Le karatéka (et la danseuse, le danseur) : le corps souple de joueurs/corps3d.js, en karategi ou en tenue de danse. Il suit les poses de gestes.js : on donne les mains et les pieds, les coudes et les genoux se trouvent seuls. */
import { corps, THREE } from '../joueurs/corps3d.js';
export { EPAULE, POIL } from '../joueurs/corps3d.js';
export const karateka = (j, ceinture = '#f7f7f7', tenue = '') => corps(j, { ceinture, tenue: tenue === 'danse' ? 'danse' : 'karate' });
// l'entre-deux de deux poses
export function meler(A, B, k) {
  const m = (a, b) => a + (b - a) * k, l = (a, b) => a.map((x, i) => m(x, b[i])), N = (a, b, d) => a || b ? l(a || d, b || d) : null; const fa = [Math.sin(A.a), 0, Math.cos(A.a)];
  const r = { b: l(A.b, B.b), a: m(A.a, B.a), v: m(A.v, B.v), p: m(A.p, B.p), t: m(A.t, B.t), o: k < 0.5 ? A.o : B.o, gG: N(A.gG, B.gG, [0, 0.05, 1]), gD: N(A.gD, B.gD, [0, 0.05, 1]) }; ['pG', 'pD', 'mG', 'mD', 'cG', 'cD'].forEach(n => { r[n] = l(A[n], B[n]); }); return r;
}
export { THREE };
